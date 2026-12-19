/* sequed-pileup.c --- read pileup layout helper for sequed (Emacs)
 *
 * Copyright (C) 2026 Bruce Rannala
 * Author: Bruce Rannala <brannala@ucdavis.edu>
 * Assisted-by: Claude:claude-opus-5-5
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>.
 *
 * Reads a region of a SAM/BAM/CRAM file with htslib and prints a
 * ready-to-display pileup as a single Emacs Lisp plist, so that the
 * Emacs side only has to `read' it, insert the rows and colour them.
 *
 * Usage:
 *   sequed-pileup [options] ALN CONTIG START END   lay out one region, exit
 *   sequed-pileup [options] -l ALN                 list contigs, exit
 *   sequed-pileup [options] -s ALN                 server mode (see below)
 *
 * Options:
 *   -f REF.fa  indexed reference FASTA (.fai); enables match/mismatch
 *              display, and is used to decode CRAM
 *   -r ROWS    maximum number of display rows (default 500); reads
 *              that do not fit are still counted in the depth
 *   -q MAPQ    skip reads with mapping quality below MAPQ (default 0)
 *   -a         include secondary, QC-fail and duplicate reads
 *   -g GAP     minimum blank columns between reads in a row (default 1)
 *   -v         print version and exit
 *   -h         print usage and exit
 *
 * Coordinates are 1-based and inclusive.  An indexed file (.bai, .csi,
 * .crai) is read through its index; an unindexed file (e.g. a small
 * plain SAM) is scanned from the start for each request.
 *
 * Server mode: requests are read from stdin, one per line:
 *   CONTIG<TAB>START<TAB>END    lay out a region
 *   contigs                     list contigs
 *   quit                        exit (as does end of input)
 * At startup the server prints (:ready "VERSION").
 *
 * Every response, in every mode, is one plist followed by a line
 * containing only ";;END".  Errors are reported as (:error "message").
 *
 * Contigs response:
 *   (:contigs (("NAME" LENGTH MAPPED) ...))
 * MAPPED is the number of mapped reads from the index, or nil when the
 * file has no index or the index keeps no counts (e.g. CRAM).
 *
 * Region response:
 *   (:contig "NAME" :start S :end E :width W
 *    :ref "ACGT..." | nil          reference for columns S..E
 *    :depth [d0 d1 ...]            aligned bases per column, all reads
 *    :rows ["..,,A*  ..." ...]     one string of width W per row
 *    :reads [(ROW BEG END REV MAPQ FLAG "NAME") ...]
 *    :ins [(ROW COL "SEQ") ...]
 *    :nreads N :hidden H)
 *
 * ROW, BEG, END and COL are 0-based (BEG/END are the read's first and
 * last column inside the window).  An insertion at COL lies between
 * columns COL-1 and COL.  Row characters, as in samtools tview:
 *   .  ,     base matches the reference (forward / reverse strand)
 *   A  a     mismatch, or any base when there is no reference
 *            (upper case forward strand, lower case reverse strand)
 *   *        deletion
 *   >  <     reference skip (CIGAR N, e.g. an intron)
 *   space    no read
 */

#include <ctype.h>
#include <getopt.h>
#include <inttypes.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <htslib/faidx.h>
#include <htslib/hts.h>
#include <htslib/sam.h>

#define SEQUED_PILEUP_VERSION "0.1.0"
#define MAX_WIDTH 100000

typedef struct {
    const char *aln_path;
    const char *ref_path;
    samFile *fp;
    sam_hdr_t *hdr;
    hts_idx_t *idx;
    faidx_t *fai;
    int max_rows;
    int min_mapq;
    int include_all;
    int gap;
    int fresh;      /* file positioned at first record */
} ctx_t;

typedef struct {
    int row;
    hts_pos_t beg, end;
    int rev, mapq;
    unsigned flag;
    char *name;
} read_t;

typedef struct {
    int row;
    hts_pos_t col;
    char *seq;
} ins_t;

static void *xrealloc(void *p, size_t n)
{
    void *q = realloc(p, n);
    if (!q) {
        fprintf(stderr, "sequed-pileup: out of memory\n");
        exit(2);
    }
    return q;
}

static void put_str(FILE *out, const char *s)
{
    putc('"', out);
    for (; *s; s++) {
        if (*s == '"' || *s == '\\')
            putc('\\', out);
        putc(*s, out);
    }
    putc('"', out);
}

static void end_response(FILE *out)
{
    fputs("\n;;END\n", out);
    fflush(out);
}

static void emit_error(FILE *out, const char *fmt, ...)
{
    char buf[1024];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf, sizeof buf, fmt, ap);
    va_end(ap);
    fputs("(:error ", out);
    put_str(out, buf);
    fputs(")", out);
}

/* Open (or reopen) the alignment file and its header and index. */
static int open_alignment(ctx_t *c)
{
    if (c->fp) {
        sam_hdr_destroy(c->hdr);
        sam_close(c->fp);
        c->hdr = NULL;
        c->fp = NULL;
    }
    c->fp = sam_open(c->aln_path, "r");
    if (!c->fp)
        return -1;
    if (c->ref_path)
        hts_set_fai_filename(c->fp, c->ref_path);
    c->hdr = sam_hdr_read(c->fp);
    if (!c->hdr)
        return -1;
    c->fresh = 1;
    return 0;
}

static void list_contigs(ctx_t *c, FILE *out)
{
    int i, n = sam_hdr_nref(c->hdr);
    fputs("(:contigs (", out);
    for (i = 0; i < n; i++) {
        if (i)
            putc(' ', out);
        putc('(', out);
        uint64_t mapped, unmapped;
        put_str(out, sam_hdr_tid2name(c->hdr, i));
        fprintf(out, " %" PRIhts_pos, sam_hdr_tid2len(c->hdr, i));
        if (c->idx && hts_idx_get_stat(c->idx, i, &mapped, &unmapped) == 0)
            fprintf(out, " %" PRIu64 ")", mapped);
        else
            fputs(" nil)", out);
    }
    fputs("))", out);
}

/* Fetch the reference for 0-based [beg, end) as an upper-case string,
 * or NULL when there is no reference for this contig. */
static char *fetch_ref(ctx_t *c, const char *contig, hts_pos_t beg,
                       hts_pos_t end)
{
    hts_pos_t len = 0, i, w = end - beg;
    char *seq, *ref;

    if (!c->fai || !faidx_has_seq(c->fai, contig))
        return NULL;
    seq = faidx_fetch_seq64(c->fai, contig, beg, end - 1, &len);
    if (!seq)
        return NULL;
    ref = xrealloc(NULL, w + 1);
    for (i = 0; i < w; i++)
        ref[i] = i < len ? toupper((unsigned char)seq[i]) : 'N';
    ref[w] = '\0';
    free(seq);
    return ref;
}

static char render_base(char base, const char *ref, hts_pos_t col, int rev)
{
    base = toupper((unsigned char)base);
    if (ref && ref[col] != 'N' && base == ref[col])
        return rev ? ',' : '.';
    return rev ? tolower((unsigned char)base) : base;
}

static int do_region(ctx_t *c, const char *contig, hts_pos_t start,
                     hts_pos_t end, FILE *out)
{
    int tid, nrows = 0, rows_cap = 0, nreads = 0, hidden = 0, ret;
    size_t nr = 0, nr_cap = 0, ni = 0, ni_cap = 0, k;
    hts_pos_t clen, w, wbeg, i;
    char **rows = NULL, *ref;
    hts_pos_t *row_last = NULL;
    int *depth;
    read_t *reads = NULL;
    ins_t *ins = NULL;
    hts_itr_t *itr = NULL;
    bam1_t *b;

    tid = sam_hdr_name2tid(c->hdr, contig);
    if (tid < 0) {
        emit_error(out, "unknown contig: %s", contig);
        return -1;
    }
    clen = sam_hdr_tid2len(c->hdr, tid);
    if (start < 1)
        start = 1;
    if (clen > 0 && end > clen)
        end = clen;
    if (end < start) {
        emit_error(out, "empty region %s:%" PRIhts_pos "-%" PRIhts_pos,
                   contig, start, end);
        return -1;
    }
    w = end - start + 1;
    if (w > MAX_WIDTH) {
        emit_error(out, "region wider than %d bases", MAX_WIDTH);
        return -1;
    }
    wbeg = start - 1;           /* 0-based reference position of column 0 */

    if (c->idx) {
        itr = sam_itr_queryi(c->idx, tid, wbeg, end);
        if (!itr) {
            emit_error(out, "index query failed for %s", contig);
            return -1;
        }
    } else {
        /* Unindexed: scan from the start, reopening if already read. */
        if (!c->fresh && open_alignment(c) < 0) {
            emit_error(out, "cannot reopen %s", c->aln_path);
            return -1;
        }
        c->fresh = 0;
    }

    ref = fetch_ref(c, contig, wbeg, end);
    depth = xrealloc(NULL, w * sizeof *depth);
    memset(depth, 0, w * sizeof *depth);
    b = bam_init1();

    for (;;) {
        hts_pos_t pos, rend, rb, re, refp, qi;
        uint32_t *cigar, n;
        uint8_t *seq;
        int row = -1, rev, has_seq;
        unsigned flag;

        ret = itr ? sam_itr_next(c->fp, itr, b) : sam_read1(c->fp, c->hdr, b);
        if (ret < 0)
            break;
        flag = b->core.flag;
        if (!itr && b->core.tid != tid)
            continue;
        if (flag & BAM_FUNMAP)
            continue;
        if (!c->include_all && (flag & (BAM_FSECONDARY | BAM_FQCFAIL | BAM_FDUP)))
            continue;
        if (b->core.qual < c->min_mapq)
            continue;
        pos = b->core.pos;
        rend = bam_endpos(b);
        rb = (pos > wbeg ? pos : wbeg) - wbeg;
        re = (rend < end ? rend : end) - wbeg - 1;
        if (re < rb)
            continue;
        nreads++;

        /* First row whose last read ends at least GAP columns before. */
        for (i = 0; i < nrows; i++)
            if (row_last[i] + c->gap < rb) {
                row = i;
                break;
            }
        if (row < 0 && nrows < c->max_rows) {
            if (nrows == rows_cap) {
                rows_cap = rows_cap ? 2 * rows_cap : 64;
                rows = xrealloc(rows, rows_cap * sizeof *rows);
                row_last = xrealloc(row_last, rows_cap * sizeof *row_last);
            }
            rows[nrows] = xrealloc(NULL, w + 1);
            memset(rows[nrows], ' ', w);
            rows[nrows][w] = '\0';
            row = nrows++;
        }
        if (row < 0)
            hidden++;

        rev = (flag & BAM_FREVERSE) != 0;
        cigar = bam_get_cigar(b);
        seq = bam_get_seq(b);
        has_seq = b->core.l_qseq > 0;
        refp = pos;
        qi = 0;
        for (n = 0; n < b->core.n_cigar; n++) {
            int op = bam_cigar_op(cigar[n]);
            hts_pos_t len = bam_cigar_oplen(cigar[n]), j, col;

            switch (op) {
            case BAM_CMATCH:
            case BAM_CEQUAL:
            case BAM_CDIFF:
                for (j = 0; j < len; j++, refp++, qi++) {
                    col = refp - wbeg;
                    if (col < 0 || col >= w)
                        continue;
                    depth[col]++;
                    if (row >= 0) {
                        char base = has_seq ? seq_nt16_str[bam_seqi(seq, qi)] : 'N';
                        rows[row][col] = has_seq ? render_base(base, ref, col, rev)
                                                 : (rev ? ',' : '.');
                    }
                }
                break;
            case BAM_CDEL:
            case BAM_CREF_SKIP:
                for (j = 0; j < len; j++, refp++) {
                    col = refp - wbeg;
                    if (row >= 0 && col >= 0 && col < w)
                        rows[row][col] = op == BAM_CDEL ? '*' : (rev ? '<' : '>');
                }
                break;
            case BAM_CINS:
                col = refp - wbeg;
                if (row >= 0 && col >= 0 && col < w) {
                    char *s = xrealloc(NULL, len + 1);
                    for (j = 0; j < len; j++)
                        s[j] = has_seq ? seq_nt16_str[bam_seqi(seq, qi + j)] : 'N';
                    s[len] = '\0';
                    if (ni == ni_cap) {
                        ni_cap = ni_cap ? 2 * ni_cap : 64;
                        ins = xrealloc(ins, ni_cap * sizeof *ins);
                    }
                    ins[ni].row = row;
                    ins[ni].col = col;
                    ins[ni].seq = s;
                    ni++;
                }
                qi += len;
                break;
            case BAM_CSOFT_CLIP:
                qi += len;
                break;
            default:            /* H, P, B: consume neither */
                break;
            }
        }

        if (row >= 0) {
            row_last[row] = re;
            if (nr == nr_cap) {
                nr_cap = nr_cap ? 2 * nr_cap : 256;
                reads = xrealloc(reads, nr_cap * sizeof *reads);
            }
            reads[nr].row = row;
            reads[nr].beg = rb;
            reads[nr].end = re;
            reads[nr].rev = rev;
            reads[nr].mapq = b->core.qual;
            reads[nr].flag = flag;
            reads[nr].name = strdup(bam_get_qname(b));
            nr++;
        }
    }

    if (ret < -1) {
        emit_error(out, "error reading %s (code %d)", c->aln_path, ret);
    } else {
        fputs("(:contig ", out);
        put_str(out, contig);
        fprintf(out, " :start %" PRIhts_pos " :end %" PRIhts_pos
                " :width %" PRIhts_pos "\n :ref ", start, end, w);
        if (ref)
            put_str(out, ref);
        else
            fputs("nil", out);
        fputs("\n :depth [", out);
        for (i = 0; i < w; i++)
            fprintf(out, i ? " %d" : "%d", depth[i]);
        fputs("]\n :rows [", out);
        for (i = 0; i < nrows; i++) {
            fputs(i ? "\n  " : "", out);
            put_str(out, rows[i]);
        }
        fputs("]\n :reads [", out);
        for (k = 0; k < nr; k++) {
            fprintf(out, "%s(%d %" PRIhts_pos " %" PRIhts_pos " %d %d %u ",
                    k ? "\n  " : "", reads[k].row, reads[k].beg, reads[k].end,
                    reads[k].rev, reads[k].mapq, reads[k].flag);
            put_str(out, reads[k].name);
            putc(')', out);
        }
        fputs("]\n :ins [", out);
        for (k = 0; k < ni; k++) {
            fprintf(out, "%s(%d %" PRIhts_pos " ", k ? " " : "",
                    ins[k].row, ins[k].col);
            put_str(out, ins[k].seq);
            putc(')', out);
        }
        fprintf(out, "]\n :nreads %d :hidden %d)", nreads, hidden);
    }

    for (i = 0; i < nrows; i++)
        free(rows[i]);
    for (k = 0; k < nr; k++)
        free(reads[k].name);
    for (k = 0; k < ni; k++)
        free(ins[k].seq);
    free(rows);
    free(row_last);
    free(reads);
    free(ins);
    free(depth);
    free(ref);
    bam_destroy1(b);
    if (itr)
        hts_itr_destroy(itr);
    return ret < -1 ? -1 : 0;
}

static int parse_pos(const char *s, hts_pos_t *v)
{
    char *endp;
    long long x = strtoll(s, &endp, 10);
    if (endp == s || *endp)
        return -1;
    *v = x;
    return 0;
}

static void handle_request(ctx_t *c, char *line, FILE *out)
{
    char *contig, *s, *e;
    hts_pos_t start, end;

    if (strcmp(line, "contigs") == 0) {
        list_contigs(c, out);
        return;
    }
    contig = strtok(line, "\t");
    s = strtok(NULL, "\t");
    e = strtok(NULL, "\t");
    if (!contig || !s || !e || parse_pos(s, &start) || parse_pos(e, &end)) {
        emit_error(out, "bad request (expected CONTIG<TAB>START<TAB>END)");
        return;
    }
    do_region(c, contig, start, end, out);
}

static void usage(FILE *out)
{
    fputs("Usage: sequed-pileup [options] ALN CONTIG START END   lay out one region\n"
          "       sequed-pileup [options] -l ALN                 list contigs\n"
          "       sequed-pileup [options] -s ALN                 server mode (requests on stdin)\n"
          "       sequed-pileup -v | -h\n"
          "\n"
          "ALN is a SAM, BAM or CRAM file; START and END are 1-based and inclusive.\n"
          "\n"
          "Options:\n"
          "  -f REF.fa  indexed reference FASTA: show matches as . and , (also decodes CRAM)\n"
          "  -r ROWS    maximum number of display rows (default 500)\n"
          "  -q MAPQ    skip reads with mapping quality below MAPQ (default 0)\n"
          "  -a         include secondary, QC-fail and duplicate reads\n"
          "  -g GAP     minimum blank columns between reads in a row (default 1)\n"
          "  -v         print version and exit\n"
          "  -h         print this help and exit\n", out);
}

int main(int argc, char **argv)
{
    ctx_t c;
    int opt, server = 0, list = 0, status = 0;

    memset(&c, 0, sizeof c);
    c.max_rows = 500;
    c.gap = 1;
    while ((opt = getopt(argc, argv, "f:r:q:ag:slvh")) != -1) {
        switch (opt) {
        case 'f': c.ref_path = optarg; break;
        case 'r': c.max_rows = atoi(optarg); break;
        case 'q': c.min_mapq = atoi(optarg); break;
        case 'a': c.include_all = 1; break;
        case 'g': c.gap = atoi(optarg); break;
        case 's': server = 1; break;
        case 'l': list = 1; break;
        case 'v': printf("sequed-pileup %s (htslib %s)\n",
                         SEQUED_PILEUP_VERSION, hts_version());
                  return 0;
        case 'h': usage(stdout); return 0;
        default: usage(stderr); return 1;
        }
    }
    if (c.max_rows < 1)
        c.max_rows = 1;
    if (c.gap < 0)
        c.gap = 0;
    if (optind >= argc || (!server && !list && argc - optind != 4)) {
        usage(stderr);
        return 1;
    }
    c.aln_path = argv[optind];
    hts_set_log_level(HTS_LOG_ERROR);

    if (open_alignment(&c) < 0) {
        emit_error(stdout, "cannot open alignment file %s", c.aln_path);
        end_response(stdout);
        return 1;
    }
    /* No index is fine: small files are scanned instead. */
    c.idx = sam_index_load3(c.fp, c.aln_path, NULL, HTS_IDX_SILENT_FAIL);
    if (c.ref_path) {
        c.fai = fai_load(c.ref_path);
        if (!c.fai) {
            emit_error(stdout, "cannot load reference index for %s", c.ref_path);
            end_response(stdout);
            return 1;
        }
    }

    if (list) {
        list_contigs(&c, stdout);
        end_response(stdout);
    } else if (server) {
        char *line = NULL;
        size_t cap = 0;
        ssize_t len;

        printf("(:ready \"%s\")", SEQUED_PILEUP_VERSION);
        end_response(stdout);
        while ((len = getline(&line, &cap, stdin)) != -1) {
            while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r'))
                line[--len] = '\0';
            if (len == 0)
                continue;
            if (strcmp(line, "quit") == 0)
                break;
            handle_request(&c, line, stdout);
            end_response(stdout);
        }
        free(line);
    } else {
        hts_pos_t start, end;
        if (parse_pos(argv[optind + 2], &start) || parse_pos(argv[optind + 3], &end)) {
            emit_error(stdout, "START and END must be integers");
            status = 1;
        } else if (do_region(&c, argv[optind + 1], start, end, stdout) < 0) {
            status = 1;
        }
        end_response(stdout);
    }

    if (c.idx)
        hts_idx_destroy(c.idx);
    if (c.fai)
        fai_destroy(c.fai);
    sam_hdr_destroy(c.hdr);
    sam_close(c.fp);
    return status;
}
