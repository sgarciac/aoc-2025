#!/bin/sh

n=50
total=0

rotate() {
    local s="$1"
    local dir="${s:0:1}"
    local m="${s:1}"

    if [ "$m" -ge 100 ]; then
        total=$((total + ( m / 100 )))
    fi

    m=$(( m % 100 ))
    if [ "$n" -ne 0 ] && [ "$dir" = "L" ] && [ "$m" -ge "$n" ]; then
        echo $dir $n $m
        total=$((total + 1))
    elif [ "$n" -ne 0 ] && [ "$dir" = "R" ] && [ "$m" -ge "$(( 100 - n ))" ]; then
        echo $dir $n $m
        total=$((total + 1))
    fi
  
    if [[ "$dir" = "R" ]]; then
        n=$(( (n + m) % 100 ))
    elif [[ "$dir" = "L" ]]; then
        n=$(( (n + (100 - m)) % 100 ))
    fi
}

while read line; do
    rotate $line
done

echo $total
