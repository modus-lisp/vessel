#!/bin/bash
# test/pc-partition.sh [CLUSTER-SECTORS MB]... -- src/pc-partition.lisp on a small disk: moved, grown, and the power cut after
# each write that matters; each time every file is there, and the same command again goes on to the end.  sfdisk, mtools, dosfstools.
set -e; H=$(cd "$(dirname "$0")" && pwd); export T=$H/pc-partition.lisp C=$H/pc-partition.py MTOOLS_SKIP_CHECK=1 PATH=$PATH:/sbin
W=$(mktemp -d "${TMPDIR:-/var/tmp}/pcp.XXXX"); trap 'rm -rf "$W"' EXIT; [ $# -gt 0 ] || set -- 1 48 8 600

disk () {                                       # SECTORS-PER-CLUSTER MB: three partitions of MB each, the first two FAT32 with files
  truncate -s $(($2*6+64))M mini.img
  printf 'label: gpt\nstart=2048,size=%dM,type=C12A7328-F81F-11D2-BA4B-00A0C93EC93B,name=modus\nsize=%dM,type=C12A7328-F81F-11D2-BA4B-00A0C93EC93B,name=modus-test\nsize=%dM,type=0FC63DAF-8483-4772-8E79-3D69D8477DE4,name=linux\n' $2 $2 $2 | sfdisk -q mini.img
  for k in 0 1; do F=$((2048+k*$2*2048)); I=mini.img@@$((F*512)); mformat -i $I -F -T $(($2*2048)) -h 16 -s 63 -H $F -c $1 ::
    for f in a b c d; do head -c $((RANDOM*200+5000)) /dev/urandom > f$k$f; mcopy -i $I f$k$f ::/; done; mmd -i $I ::/dir; mcopy -i $I f${k}a ::/dir/x; done
  md5sum f* > sums; }
run () { sbcl --script $T "$@" 2>&1 | grep -v "^;\|^$" || true; }
one () { w=$1 c=$3 d=$PWD/w-$1-$3; mkdir -p $d/o; sbcl --script $T $2 $d $w $c > /dev/null 2>&1; x=$(python3 $C $d/$c.img sums)
  y=$(sbcl --script $T $d/$c.img $d/o $w all 2>&1 | tail -3 | tr "\n" "|" | cut -c1-300); z=$(python3 $C $d/o/all.img sums final)
  [ "$x$z" = okok ] && echo "$w ok" || echo "FAIL $w cut $c: $x / $z / $y" | tr "\n" " "; rm -rf $d; }
export -f one; : > $W/all
while [ $# -gt 1 ]; do mkdir $W/$1; cd $W/$1; disk $1 $2; shift 2; mkdir out
  M=$(run mini.img out MOVE all | sed -n 's/.*after \([0-9]*\) writes/\1/p'); mv out/all.img moved.img
  G=$(run moved.img out GROW all | sed -n 's/.*after \([0-9]*\) writes/\1/p'); python3 $C out/all.img sums final; rm out/all.img
  { for c in 0 1 700 $(seq $((M-10)) $((M-1))); do echo MOVE mini.img $c; done; for c in $(seq 0 $((G-1))); do echo GROW moved.img $c; done; } |
    xargs -P ${JOBS:-16} -L 1 bash -c 'one $0 $1 $2' >> $W/all; done
sort $W/all | uniq -c; ! grep -q FAIL $W/all && echo "pc-partition: PASS ($(wc -l < $W/all) cuts)"
