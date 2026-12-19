#!/usr/bin/env python3
"""Check sequed-pileup against `samtools mpileup`, column by column.

Usage: compare_mpileup.py HELPER SAMTOOLS ALN REF CONTIG START END

For every reference column in START..END, the multiset of symbols in
that column of the helper's rows (. , A a * > <) must equal the symbols
mpileup reports for the same position, the helper's depth must equal
mpileup's count of aligned bases, and the insertions (position and
sequence) must agree.  mpileup is run with every filter and quality
adjustment turned off except the default flag filter, which matches
the helper's default read filter.
"""

import re
import subprocess
import sys
from collections import Counter


def read_plist(text):
    """Pull the pieces we need out of the helper's plist output."""
    body = text.split("\n;;END")[0]
    if body.startswith("(:error"):
        sys.exit("helper error: " + body)
    start = int(re.search(r":start (\d+)", body).group(1))
    width = int(re.search(r":width (\d+)", body).group(1))
    depth = [int(x) for x in re.search(r":depth \[([^\]]*)\]", body).group(1).split()]
    rows = re.findall(r'"([^"]*)"', re.search(r":rows \[(.*?)\]\n", body, re.S).group(1))
    ins = re.findall(r'\((\d+) (\d+) "([^"]*)"\)', re.search(r":ins \[(.*?)\]\n", body, re.S).group(1))
    hidden = int(re.search(r":hidden (\d+)", body).group(1))
    return start, width, depth, rows, ins, hidden


def parse_mpileup_bases(s):
    """Return (Counter of column symbols, list of (signed len, seq) indels)."""
    syms, indels, i = Counter(), [], 0
    while i < len(s):
        ch = s[i]
        if ch == "^":
            i += 2
            continue
        if ch == "$":
            i += 1
            continue
        if ch in "+-":
            m = re.match(r"\d+", s[i + 1:])
            n = int(m.group(0))
            j = i + 1 + len(m.group(0))
            if ch == "+":
                indels.append(s[j:j + n].upper())
            i = j + n
            continue
        if ch == "#":           # reverse-strand deletion in some versions
            ch = "*"
        syms[ch] += 1
        i += 1
    return syms, indels


def main():
    helper, samtools, aln, ref, contig, start, end = sys.argv[1:8]
    start, end = int(start), int(end)

    out = subprocess.run([helper, "-r", "1000000", "-f", ref, aln, contig, str(start), str(end)],
                         capture_output=True, text=True, check=True).stdout
    hstart, width, depth, rows, ins, hidden = read_plist(out)
    assert hidden == 0, "rows were capped; cannot compare"

    mp = subprocess.run([samtools, "mpileup", "-a", "-B", "-x", "-A", "-Q", "0", "-q", "0",
                         "-d", "0", "-f", ref, "-r", "{%s}:%d-%d" % (contig, start, end), aln],
                        capture_output=True, text=True, check=True).stdout

    mp_syms, mp_ins = {}, Counter()
    for line in mp.splitlines():
        f = line.split("\t")
        pos = int(f[1])
        if f[3] == "0":         # -a prints "*" as a placeholder for no reads
            continue
        syms, indels = parse_mpileup_bases(f[4])
        mp_syms[pos] = syms
        for seq in indels:      # inserted after pos == before column pos+1
            mp_ins[(pos + 1, seq)] += 1

    bad = 0
    for col in range(width):
        pos = hstart + col
        ours = Counter(r[col] for r in rows if r[col] != " ")
        theirs = mp_syms.get(pos, Counter())
        aligned = sum(v for k, v in theirs.items() if k not in "*<>")
        if ours != theirs or depth[col] != aligned:
            bad += 1
            if bad <= 10:
                print("pos %d: helper %s depth %d | mpileup %s aligned %d"
                      % (pos, dict(ours), depth[col], dict(theirs), aligned))

    our_ins = Counter((hstart + int(c), s.upper()) for _, c, s in ins)
    # mpileup reports an insertion at the last window position too, which
    # the helper drops (it would sit after the final column).
    mp_ins = Counter({k: v for k, v in mp_ins.items() if k[0] <= end})
    if our_ins != mp_ins:
        bad += 1
        print("insertions differ: only helper %s, only mpileup %s"
              % (dict(our_ins - mp_ins), dict(mp_ins - our_ins)))

    nins = sum(our_ins.values())
    print("%s:%d-%d  %d columns, %d rows, %d insertions: %s"
          % (contig, start, end, width, len(rows), nins, "OK" if bad == 0 else "%d MISMATCHES" % bad))
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
