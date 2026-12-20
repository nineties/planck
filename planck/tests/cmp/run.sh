g=$1
for v in new v9; do
  cp planck/tests/cmp/$v.txt planck/lib/pe.pk
  n=0
  for f in $(cat planck/tests/cmp/group_$g.txt); do
    o=/tmp/nail_${v}_$(basename $f).txt
    ( s=$(date +%s); timeout 3000 ./planck-bin/planck planck/tests/cmp/$f.pk > $o 2>&1 < /dev/null; echo "exit $? $(( $(date +%s) - s ))s" >> $o ) &
    n=$((n+1))
    [ $((n % 4)) = 0 ] && wait
  done
  wait
done
for v in new v9; do
  for f in $(cat planck/tests/cmp/group_$g.txt); do
    echo "=====FILE $v $f"
    cat /tmp/nail_${v}_$(basename $f).txt
  done
done
