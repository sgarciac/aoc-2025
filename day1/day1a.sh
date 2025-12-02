#!/bin/sh

n=50
total=0

rotate() {
    local s="$1"
    local dir="${s:0:1}"
    local m="${s:1}"

    if [[ "$dir" = "R" ]]; then
        n=$(( (n + m) % 100 ))
    elif [[ "$dir" = "L" ]]; then
        n=$(( (n + (100 - m)) % 100 ))
    fi
   if [ "$n" -eq 0 ]; then
    total=$((total + 1))
   fi
}

while read line; do
    rotate $line
done

echo $total
