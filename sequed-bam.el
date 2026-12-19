;;; sequed-bam.el --- Read pileup viewer for SAM/BAM/CRAM files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bruce Rannala

;; Author: Bruce Rannala <brannala@ucdavis.edu>
;; Assisted-by: Claude:claude-opus-5-5
;; URL: https://github.com/brannala/sequed
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A scrollable read pileup viewer.  `M-x sequed-bam-view' asks for an
;; alignment file (SAM, BAM or CRAM), an optional reference FASTA, a
;; contig and a position, and shows the reads stacked under the
;; reference, in the style of `samtools tview'.
;;
;; The layout work is done by the `sequed-pileup' helper program (in
;; the pileup/ directory of this package, built with
;; `M-x sequed-bam-build-helper'), which uses htslib.  The viewer keeps
;; one helper running per buffer and asks it for a new stretch of the
;; reference whenever the view nears either end of what is loaded, so
;; the whole contig can be scrolled left and right.
;;
;; Display (with a reference):
;;   .  ,   base matches the reference (forward / reverse strand)
;;   A  a   mismatch (upper case forward, lower case reverse)
;;   *      deletion             > <   reference skip (e.g. intron)
;;   an underlined base has an insertion just before it
;;
;; Keys in `sequed-bam-mode':
;;   f / b        scroll right / left by a screen
;;   < / >        start / end of the contig
;;   j, C-c C-b   jump to POS, CONTIG or CONTIG:POS
;;   c            choose another contig
;;   d            toggle showing matching bases as letters or dots
;;   i            describe the read at point
;;   w            copy the name of the read at point
;;   g            reload the current view
;;   n / p        next / previous row
;;   q            quit

;;; Code:

(require 'sequed)
(require 'cl-lib)
(require 'subr-x)

(defgroup sequed-bam nil
  "Read pileup viewer for SAM/BAM/CRAM files."
  :group 'sequed
  :prefix "sequed-bam-")

(defconst sequed-bam--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory sequed-bam was loaded from.")

(defcustom sequed-bam-program
  (let ((local (expand-file-name "pileup/sequed-pileup" sequed-bam--directory)))
    (if (file-executable-p local)
        local
      (or (executable-find "sequed-pileup") local)))
  "Path of the sequed-pileup helper program."
  :type 'file)

(defcustom sequed-bam-max-rows 300
  "Maximum number of read rows to display.
Reads that do not fit are still counted in the coverage."
  :type 'integer)

(defcustom sequed-bam-min-mapq 0
  "Hide reads with a mapping quality below this."
  :type 'integer)

(defcustom sequed-bam-chunk-width 2000
  "Minimum number of reference columns to load at a time.
At least four window widths are always loaded."
  :type 'integer)

(defcustom sequed-bam-show-bases nil
  "Non-nil means show bases that match the reference as letters, not dots."
  :type 'boolean)

(defcustom sequed-bam-timeout 60
  "Seconds to wait for the helper to answer a request."
  :type 'number)

(defface sequed-bam-match '((t :inherit shadow))
  "Face for read bases that match the reference."
  :group 'sequed-bam)

(defface sequed-bam-base-n '((t :background "gray50"))
  "Face for N and other ambiguous bases."
  :group 'sequed-bam)

(defface sequed-bam-deletion '((t :weight bold))
  "Face for deletions."
  :group 'sequed-bam)

(defface sequed-bam-skip '((t :inherit shadow))
  "Face for reference skips (CIGAR N)."
  :group 'sequed-bam)

(defface sequed-bam-insertion
  '((t :underline (:color "magenta" :style line) :weight bold))
  "Face for the base just after an insertion."
  :group 'sequed-bam)

(defface sequed-bam-ruler '((t :inherit shadow))
  "Face for the position ruler."
  :group 'sequed-bam)

(defface sequed-bam-coverage '((t :foreground "steel blue"))
  "Face for the coverage bar."
  :group 'sequed-bam)

;;;; Buffer state

(defvar-local sequed-bam--process nil "The helper process for this buffer.")
(defvar-local sequed-bam--file nil "Alignment file shown in this buffer.")
(defvar-local sequed-bam--reference nil "Reference FASTA, or nil.")
(defvar-local sequed-bam--contigs nil "List of (NAME LENGTH MAPPED).")
(defvar-local sequed-bam--contig nil "Contig being shown.")
(defvar-local sequed-bam--contig-len nil "Length of `sequed-bam--contig'.")
(defvar-local sequed-bam--start nil "Reference position of column 0.")
(defvar-local sequed-bam--end nil "Reference position of the last column.")
(defvar-local sequed-bam--width nil "Number of columns loaded.")
(defvar-local sequed-bam--data nil "Last region plist from the helper.")
(defvar-local sequed-bam--header-lines 0 "Lines above the first read row.")
(defvar-local sequed-bam--reads-by-row nil "Vector of read lists, one per row.")
(defvar-local sequed-bam--insertions nil "Hash of (ROW . COL) to inserted sequence.")
(defvar-local sequed-bam--loading nil "Non-nil while a region is being loaded.")
(defvar-local sequed-bam--pre-hscroll nil "Window hscroll before the current command.")

;;;; Talking to the helper

(defun sequed-bam--start-process (file reference)
  "Start the helper in server mode on FILE with REFERENCE; return it."
  (unless (file-executable-p sequed-bam-program)
    (user-error "The sequed-pileup helper is not built; run M-x sequed-bam-build-helper"))
  (let* ((stderr (generate-new-buffer " *sequed-pileup stderr*"))
         (proc (make-process
                :name "sequed-pileup"
                :buffer (generate-new-buffer " *sequed-pileup*")
                :command (append (list sequed-bam-program "-s"
                                       "-r" (number-to-string sequed-bam-max-rows)
                                       "-q" (number-to-string sequed-bam-min-mapq))
                                 (and reference (list "-f" reference))
                                 (list file))
                :connection-type 'pipe
                :coding 'utf-8-unix
                :noquery t
                :stderr stderr)))
    (process-put proc 'stderr stderr)
    (sequed-bam--response proc)         ; the (:ready ...) banner
    proc))

(defun sequed-bam--kill-process (proc)
  "Stop PROC and kill its buffers."
  (when proc
    (let ((buf (process-buffer proc))
          (err (process-get proc 'stderr)))
      (delete-process proc)
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (buffer-live-p err) (kill-buffer err)))))

(defun sequed-bam--response (proc)
  "Wait for the next complete response from PROC and return it."
  (let ((buf (process-buffer proc))
        (deadline (+ (float-time) sequed-bam-timeout)))
    (with-current-buffer buf
      (while (progn (goto-char (point-min))
                    (not (search-forward "\n;;END\n" nil t)))
        (unless (process-live-p proc)
          (let ((err (process-get proc 'stderr)))
            (error "The sequed-pileup helper stopped: %s"
                   (string-trim (if (buffer-live-p err)
                                    (with-current-buffer err (buffer-string))
                                  "")))))
        (when (> (float-time) deadline)
          (error "The sequed-pileup helper did not answer within %s seconds"
                 sequed-bam-timeout))
        (accept-process-output proc 0.1))
      (goto-char (point-min))
      (let ((value (read (current-buffer))))
        (erase-buffer)
        (when (plist-get value :error)
          (user-error "sequed-pileup: %s" (plist-get value :error)))
        value))))

(defun sequed-bam--request (line)
  "Send LINE to this buffer's helper and return its response."
  (unless (process-live-p sequed-bam--process)
    (setq sequed-bam--process
          (sequed-bam--start-process sequed-bam--file sequed-bam--reference)))
  (process-send-string sequed-bam--process (concat line "\n"))
  (sequed-bam--response sequed-bam--process))

;;;; Rendering

(defconst sequed-bam--run-regexp
  "\\.+\\|,+\\|[Aa]+\\|[Cc]+\\|[Gg]+\\|[Tt]+\\|\\*+\\|[<>]+\\|[^ .,AaCcGgTt*<>]+"
  "Matches a run of row characters that share a face.")

(defun sequed-bam--run-face (char)
  "Face for a run of CHAR."
  (pcase char
    ((or ?. ?,) 'sequed-bam-match)
    ((or ?A ?a) 'sequed-base-a)
    ((or ?C ?c) 'sequed-base-c)
    ((or ?G ?g) 'sequed-base-g)
    ((or ?T ?t) 'sequed-base-t)
    (?* 'sequed-bam-deletion)
    ((or ?< ?>) 'sequed-bam-skip)
    (_ 'sequed-bam-base-n)))

(defun sequed-bam--propertize (raw &optional ref)
  "Return RAW with faces; with REF, write matching bases as letters."
  (let ((s (copy-sequence raw))
        (i 0))
    (while (string-match sequed-bam--run-regexp raw i)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (char (aref raw beg)))
        (when (and ref (memq char '(?. ?,)))
          (let ((bases (substring ref beg end)))
            (store-substring s beg (if (eq char ?,) (downcase bases) bases))))
        (put-text-property beg end 'face (sequed-bam--run-face char) s)
        (setq i end)))
    s))

(defun sequed-bam--ruler (start end width)
  "Ruler string for columns START..END, WIDTH characters long."
  (let* ((ruler (make-string width ?\s))
         (digits (length (number-to-string end)))
         (step (* 10 (/ (+ digits 10) 10)))
         (pos (* step (/ (+ start step -1) step))))
    (while (<= pos end)
      (let ((label (number-to-string pos))
            (col (- pos start)))
        (when (<= (+ col (length label)) width)
          (store-substring ruler col label)))
      (setq pos (+ pos step)))
    (propertize ruler 'face 'sequed-bam-ruler)))

(defun sequed-bam--coverage (depth)
  "Coverage bar string for the DEPTH vector."
  (let ((top (max 1 (cl-reduce #'max depth :initial-value 0)))
        (bars "▁▂▃▄▅▆▇█"))
    (propertize
     (concat (cl-map 'vector
                     (lambda (d)
                       (if (zerop d)
                           ?\s
                         (aref bars (1- (/ (+ (* 8 d) top -1) top)))))
                     depth))
     'face 'sequed-bam-coverage)))

(defun sequed-bam--install (data)
  "Store the region DATA from the helper in buffer variables."
  (setq sequed-bam--data data
        sequed-bam--start (plist-get data :start)
        sequed-bam--end (plist-get data :end)
        sequed-bam--width (plist-get data :width))
  (let ((by-row (make-vector (length (plist-get data :rows)) nil))
        (ins (make-hash-table :test 'equal)))
    (seq-doseq (r (plist-get data :reads))
      (push r (aref by-row (car r))))
    (seq-doseq (i (plist-get data :ins))
      (puthash (cons (nth 0 i) (nth 1 i)) (nth 2 i) ins))
    (setq sequed-bam--reads-by-row by-row
          sequed-bam--insertions ins)))

(defun sequed-bam--render ()
  "Redraw the buffer from `sequed-bam--data'."
  (let* ((data sequed-bam--data)
         (ref (plist-get data :ref))
         (letters (and sequed-bam-show-bases ref))
         (inhibit-read-only t)
         (lines (list (sequed-bam--ruler sequed-bam--start sequed-bam--end
                                         sequed-bam--width)
                      (sequed-bam--coverage (plist-get data :depth)))))
    (when ref
      (setq lines (append lines (list (sequed-bam--propertize ref)))))
    (setq sequed-bam--header-lines (length lines))
    (erase-buffer)
    (insert (mapconcat #'identity lines "\n") "\n")
    (seq-doseq (row (plist-get data :rows))
      (insert (sequed-bam--propertize row (and letters ref)) "\n"))
    (maphash (lambda (key _seq)
               (let ((pos (sequed-bam--pos (+ sequed-bam--header-lines (car key))
                                           (cdr key))))
                 (add-face-text-property pos (1+ pos) 'sequed-bam-insertion)))
             sequed-bam--insertions)
    (set-buffer-modified-p nil)))

;;;; Positions
;; Every line is exactly `sequed-bam--width' characters, so a buffer
;; position maps directly to a line and column.

(defun sequed-bam--pos (line col)
  "Buffer position of LINE and COL (both 0-based)."
  (+ (point-min) (* line (1+ sequed-bam--width)) col))

(defun sequed-bam--line-col (&optional pos)
  "Return (LINE . COL) of POS, default point, both 0-based."
  (let ((off (- (or pos (point)) (point-min))))
    (cons (/ off (1+ sequed-bam--width))
          (min (1- sequed-bam--width) (% off (1+ sequed-bam--width))))))

(defun sequed-bam--nlines ()
  "Number of lines in the view."
  (+ sequed-bam--header-lines (length (plist-get sequed-bam--data :rows))))

(defun sequed-bam--read-at (line col)
  "The read shown at LINE and COL, or nil."
  (let ((row (- line sequed-bam--header-lines)))
    (when (and (>= row 0) (< row (length sequed-bam--reads-by-row)))
      (cl-find-if (lambda (r) (<= (nth 1 r) col (nth 2 r)))
                  (aref sequed-bam--reads-by-row row)))))

;;;; Loading regions

(defun sequed-bam--load (contig pos &optional new-contig offset)
  "Show CONTIG with reference position POS at point.
Point keeps its row and its place on the screen, or is put OFFSET
columns from the left edge of the window.  NEW-CONTIG non-nil means
move to the first read row instead of keeping the row."
  (let* ((win (get-buffer-window nil))
         (ww (if win (window-body-width win) 80))
         (old (and sequed-bam--data (not new-contig) (sequed-bam--line-col)))
         (offset (max 0 (min (1- ww)
                             (cond (offset)
                                   ((and win old)
                                    (- (current-column) (window-hscroll win)))
                                   (t (/ ww 2))))))
         (len (or (nth 1 (assoc contig sequed-bam--contigs))
                  (user-error "Unknown contig: %s" contig)))
         (w (min len (max sequed-bam-chunk-width (* 4 ww))))
         (pos (max 1 (min pos len)))
         (start (max 1 (min (- pos (/ w 2)) (1+ (- len w)))))
         (data (let ((sequed-bam--loading t))
                 (sequed-bam--request
                  (format "%s\t%d\t%d" contig start (+ start w -1))))))
    (setq sequed-bam--contig contig
          sequed-bam--contig-len len)
    (sequed-bam--install data)
    (sequed-bam--render)
    (let ((line (min (1- (sequed-bam--nlines))
                     (if old (car old) sequed-bam--header-lines)))
          (col (- pos sequed-bam--start)))
      (goto-char (sequed-bam--pos line col))
      (when win
        (set-window-point win (point))
        (set-window-hscroll win (max 0 (- col offset)))))))

(defun sequed-bam--note-hscroll ()
  "Remember the window's hscroll before a command.  Run from `pre-command-hook'."
  (let ((win (get-buffer-window nil)))
    (setq sequed-bam--pre-hscroll (and win (window-hscroll win)))))

(defun sequed-bam--maybe-reload ()
  "Load a new region when the view nears the edge of the loaded one.
Run from `post-command-hook'.  Errors are reported, not signalled, so
that Emacs does not remove this function from the hook."
  (condition-case err
      (sequed-bam--maybe-reload-1)
    (error (message "sequed-bam: %s" (error-message-string err))))
  ;; The mode line describes point, and redisplay skips the mode line
  ;; when only point has moved.
  (force-mode-line-update))

(defun sequed-bam--maybe-reload-1 ()
  "Body of `sequed-bam--maybe-reload'."
  (let ((win (get-buffer-window nil)))
    (when (and win sequed-bam--data (not sequed-bam--loading))
      (let* ((ww (window-body-width win))
             (hs (window-hscroll win))
             (col (current-column))
             (margin (/ ww 2))
             (w sequed-bam--width)
             (target (+ hs (/ ww 2))))
        (cond
         ;; The command scrolled the view itself (e.g. the mouse wheel)
         ;; and left point off screen.  A command that only moves point
         ;; leaves hscroll alone, and redisplay then follows point.
         ((and (not (eql hs sequed-bam--pre-hscroll))
               (not (<= hs col (+ hs ww -1)))
               (>= target w))
          ;; Scrolled past the loaded columns: load where the view is.
          (sequed-bam--load sequed-bam--contig (+ sequed-bam--start target)
                            nil (/ ww 2)))
         (t
          (when (and (not (eql hs sequed-bam--pre-hscroll))
                     (not (<= hs col (+ hs ww -1))))
            (move-to-column target)
            (setq col (current-column)))
          (when (or (and (< (min col hs) margin) (> sequed-bam--start 1))
                    (and (> (max col (+ hs ww)) (- w margin))
                         (< sequed-bam--end sequed-bam--contig-len)))
            (sequed-bam--load sequed-bam--contig (+ sequed-bam--start col)))))))))

(defun sequed-bam--current-pos ()
  "Reference position at point."
  (+ sequed-bam--start (cdr (sequed-bam--line-col))))

;;;; Mode line and header line

(defun sequed-bam--mode-line ()
  "Mode line text describing point."
  (if (not sequed-bam--data)
      ""
    (let* ((lc (sequed-bam--line-col))
           (line (car lc))
           (col (cdr lc))
           (ref (plist-get sequed-bam--data :ref))
           (read (sequed-bam--read-at line col))
           (ins (gethash (cons (- line sequed-bam--header-lines) col)
                         sequed-bam--insertions)))
      (concat
       (format " %s:%d" sequed-bam--contig (+ sequed-bam--start col))
       (if ref (format "  ref:%c" (aref ref col)) "")
       (format "  depth:%d" (aref (plist-get sequed-bam--data :depth) col))
       (if read
           (format "  %s %s MQ%d"
                   (truncate-string-to-width (nth 6 read) 32 nil nil "…")
                   (if (= (nth 3 read) 1) "-" "+")
                   (nth 4 read))
         "")
       (if ins
           (format "  ins:+%d %s" (length ins)
                   (truncate-string-to-width ins 16 nil nil "…"))
         "")))))

(defun sequed-bam--header-line ()
  "Header line text describing the loaded region."
  (if (not sequed-bam--data)
      ""
    (let ((hidden (plist-get sequed-bam--data :hidden)))
      (format " %s  %s:%d-%d of %d  reads:%d%s%s"
              (file-name-nondirectory sequed-bam--file)
              sequed-bam--contig sequed-bam--start sequed-bam--end
              sequed-bam--contig-len
              (plist-get sequed-bam--data :nreads)
              (if (> hidden 0)
                  (propertize (format " (%d not shown: raise sequed-bam-max-rows)" hidden)
                              'face 'warning)
                "")
              (if sequed-bam--reference "" "  [no reference]")))))

;;;; Commands

(defun sequed-bam-scroll-right (&optional n)
  "Move the view N screens to the right."
  (interactive "p")
  (sequed-bam--shift (* (or n 1) (window-body-width))))

(defun sequed-bam-scroll-left (&optional n)
  "Move the view N screens to the left."
  (interactive "p")
  (sequed-bam--shift (- (* (or n 1) (window-body-width)))))

(defun sequed-bam--shift (cols)
  "Move point and the view COLS columns along the reference."
  (let* ((win (selected-window))
         (offset (- (current-column) (window-hscroll win)))
         (pos (max 1 (min sequed-bam--contig-len (+ (sequed-bam--current-pos) cols))))
         (col (- pos sequed-bam--start)))
    (if (< -1 col sequed-bam--width)
        (progn
          (move-to-column col)
          (set-window-hscroll win (max 0 (- col offset))))
      (sequed-bam--load sequed-bam--contig pos))))

(defun sequed-bam-contig-start ()
  "Go to the start of the contig."
  (interactive)
  (sequed-bam--load sequed-bam--contig 1))

(defun sequed-bam-contig-end ()
  "Go to the end of the contig."
  (interactive)
  (sequed-bam--load sequed-bam--contig sequed-bam--contig-len))

(defun sequed-bam--parse-location (text)
  "Parse TEXT as POS, CONTIG or CONTIG:POS; return (CONTIG . POS)."
  (let ((s (string-trim text))
        (num (lambda (x) (string-to-number (replace-regexp-in-string "," "" x)))))
    (cond
     ((string-match-p "\\`[0-9,]+\\'" s) (cons sequed-bam--contig (funcall num s)))
     ((assoc s sequed-bam--contigs) (cons s 1))
     ((and (string-match "\\`\\(.+\\):\\([0-9,]+\\)\\'" s)
           (assoc (match-string 1 s) sequed-bam--contigs))
      (cons (match-string 1 s) (funcall num (match-string 2 s))))
     (t (user-error "Unknown position or contig: %s" s)))))

(defun sequed-bam-jump (location)
  "Jump to LOCATION: a position, a contig, or CONTIG:POS."
  (interactive (list (read-string "Go to (POS, CONTIG or CONTIG:POS): ")))
  (let ((loc (sequed-bam--parse-location location)))
    (sequed-bam--load (car loc) (cdr loc)
                      (not (equal (car loc) sequed-bam--contig)))))

(defun sequed-bam--read-contig (contigs)
  "Ask for one of CONTIGS.
The default is the first contig that has reads mapped to it."
  (let* ((default (car (or (cl-find-if (lambda (c) (and (nth 2 c) (> (nth 2 c) 0)))
                                       contigs)
                           (car contigs))))
         (completion-extra-properties
          (list :annotation-function
                (lambda (name)
                  (let ((c (assoc name contigs)))
                    (format "  %d bp%s" (nth 1 c)
                            (if (nth 2 c) (format ", %d reads" (nth 2 c)) "")))))))
    (if (= (length contigs) 1)
        (caar contigs)
      (completing-read (format "Contig (default %s): " default)
                       contigs nil t nil nil default))))

(defun sequed-bam-select-contig (contig)
  "Show the start of CONTIG."
  (interactive (list (sequed-bam--read-contig sequed-bam--contigs)))
  (sequed-bam--load contig 1 t))

(defun sequed-bam-toggle-bases ()
  "Toggle showing matching bases as letters or as dots."
  (interactive)
  (setq-local sequed-bam-show-bases (not sequed-bam-show-bases))
  (let ((pt (point))
        (hs (window-hscroll)))
    (sequed-bam--render)
    (goto-char pt)
    (set-window-hscroll (selected-window) hs))
  (message "Matching bases shown as %s" (if sequed-bam-show-bases "letters" "dots")))

(defconst sequed-bam--flag-names
  '((1 . "paired") (2 . "proper-pair") (8 . "mate-unmapped")
    (16 . "reverse") (32 . "mate-reverse") (64 . "first") (128 . "second")
    (256 . "secondary") (512 . "qc-fail") (1024 . "duplicate")
    (2048 . "supplementary"))
  "SAM flag bits and their names.")

(defun sequed-bam-read-info ()
  "Describe the read at point."
  (interactive)
  (let* ((lc (sequed-bam--line-col))
         (read (or (sequed-bam--read-at (car lc) (cdr lc))
                   (user-error "No read at point")))
         (flag (nth 5 read))
         (names (mapconcat #'cdr
                           (cl-remove-if-not (lambda (f) (/= 0 (logand flag (car f))))
                                             sequed-bam--flag-names)
                           ",")))
    (message "%s  %s strand  MAPQ %d  flag %d%s  (loaded part %d-%d)"
             (nth 6 read) (if (= (nth 3 read) 1) "reverse" "forward")
             (nth 4 read) flag
             (if (string-empty-p names) "" (format " (%s)" names))
             (+ sequed-bam--start (nth 1 read))
             (+ sequed-bam--start (nth 2 read)))))

(defun sequed-bam-copy-read-name ()
  "Copy the name of the read at point to the kill ring."
  (interactive)
  (let* ((lc (sequed-bam--line-col))
         (read (or (sequed-bam--read-at (car lc) (cdr lc))
                   (user-error "No read at point"))))
    (kill-new (nth 6 read))
    (message "Copied %s" (nth 6 read))))

(defun sequed-bam-refresh (&rest _)
  "Reload the current view from the file."
  (interactive)
  (sequed-bam--load sequed-bam--contig (sequed-bam--current-pos)))

(defun sequed-bam-quit ()
  "Quit the viewer and kill its buffer."
  (interactive)
  (quit-window t))

;;;###autoload
(defun sequed-bam-build-helper ()
  "Build the sequed-pileup helper program (needs a C compiler and htslib)."
  (interactive)
  (let ((default-directory (expand-file-name "pileup/" sequed-bam--directory)))
    (compile "make")))

;;;; Mode

(defvar sequed-bam-mode-map
  (let ((m (make-sparse-keymap)))
    (set-keymap-parent m special-mode-map)
    (define-key m "f" #'sequed-bam-scroll-right)
    (define-key m "b" #'sequed-bam-scroll-left)
    (define-key m "<" #'sequed-bam-contig-start)
    (define-key m ">" #'sequed-bam-contig-end)
    (define-key m "j" #'sequed-bam-jump)
    (define-key m (kbd "C-c C-b") #'sequed-bam-jump)
    (define-key m "c" #'sequed-bam-select-contig)
    (define-key m "d" #'sequed-bam-toggle-bases)
    (define-key m "i" #'sequed-bam-read-info)
    (define-key m "w" #'sequed-bam-copy-read-name)
    (define-key m "n" #'next-line)
    (define-key m "p" #'previous-line)
    (define-key m "q" #'sequed-bam-quit)
    (define-key m [menu-bar sequedbam]
      (cons "SequEdBam" (make-sparse-keymap "SequEdBam")))
    (define-key m [menu-bar sequedbam quit] '("Quit" . sequed-bam-quit))
    (define-key m [menu-bar sequedbam bases] '("Toggle Bases/Dots" . sequed-bam-toggle-bases))
    (define-key m [menu-bar sequedbam info] '("Describe Read" . sequed-bam-read-info))
    (define-key m [menu-bar sequedbam contig] '("Choose Contig" . sequed-bam-select-contig))
    (define-key m [menu-bar sequedbam jump] '("Jump to Position" . sequed-bam-jump))
    m)
  "Keymap used in `sequed-bam-mode'.")

(define-derived-mode sequed-bam-mode special-mode "SequEdBam"
  "Major mode for viewing read pileups from SAM/BAM/CRAM files.

\\{sequed-bam-mode-map}"
  (setq truncate-lines t)
  (setq-local revert-buffer-function #'sequed-bam-refresh)
  (setq header-line-format '(:eval (sequed-bam--header-line)))
  (setq mode-line-format
        (list "%e" mode-line-front-space mode-line-buffer-identification
              '(:eval (sequed-bam--mode-line))
              "   " mode-line-modes mode-line-misc-info mode-line-end-spaces))
  (add-hook 'pre-command-hook #'sequed-bam--note-hscroll nil t)
  (add-hook 'post-command-hook #'sequed-bam--maybe-reload nil t)
  (add-hook 'kill-buffer-hook
            (lambda () (sequed-bam--kill-process sequed-bam--process))
            nil t))

(defun sequed-bam--guess-reference (file)
  "Guess a reference FASTA for alignment FILE, or nil."
  (let ((re "\\.\\(?:fa\\|fasta\\|fna\\)\\(?:\\.gz\\)?\\'"))
    (or (and buffer-file-name (string-match-p re buffer-file-name) buffer-file-name)
        (let ((found (directory-files (file-name-directory file) t re)))
          (and (= (length found) 1) (car found))))))

(defun sequed-bam--read-reference (file)
  "Ask for a reference FASTA for FILE; return nil for none."
  (let* ((guess (sequed-bam--guess-reference file))
         (answer (read-file-name "Reference FASTA (empty for none): "
                                 (file-name-directory (or guess file))
                                 nil nil
                                 (and guess (file-name-nondirectory guess)))))
    (unless (or (string-empty-p answer) (file-directory-p answer))
      (expand-file-name answer))))

;;;###autoload
(defun sequed-bam-view (file &optional reference contig pos)
  "View the read pileup of alignment FILE (SAM, BAM or CRAM).
REFERENCE is an indexed FASTA used to show mismatches, or nil.
CONTIG and POS give the place to show; when called interactively
you are asked for them."
  (interactive
   (let ((file (expand-file-name
                (read-file-name "Alignment file (SAM/BAM/CRAM): " nil nil t))))
     (list file (sequed-bam--read-reference file))))
  (let* ((ask (called-interactively-p 'any))
         (file (expand-file-name file))
         (reference (and reference (expand-file-name reference)))
         (buf (generate-new-buffer
               (format "*sequed-bam: %s*" (file-name-nondirectory file)))))
    (condition-case err
        (with-current-buffer buf
          (sequed-bam-mode)
          (setq sequed-bam--file file
                sequed-bam--reference reference)
          (setq sequed-bam--contigs (plist-get (sequed-bam--request "contigs") :contigs))
          (unless sequed-bam--contigs
            (user-error "No contigs in %s" file))
          (let ((contig (or contig (sequed-bam--read-contig sequed-bam--contigs))))
            (setq pos (or pos (if ask (read-number "Position: " 1) 1)))
            (pop-to-buffer buf)
            (sequed-bam--load contig pos t)))
      ((error quit)
       (kill-buffer buf)
       (signal (car err) (cdr err))))
    buf))

(provide 'sequed-bam)

;;; sequed-bam.el ends here
