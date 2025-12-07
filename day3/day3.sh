#!/bin/bash

max_digit_pos_cut() {
    local s="$1"
    local n="$2"

    local cut="${s:0:${#s}-n}"

    local max=-1
    local pos=-1

    for ((i=0; i<${#cut}; i++)); do
        digit="${cut:i:1}"
        if (( digit > max )); then
            max="$digit"
            pos="$i"
        fi
    done

    echo "$max ${s:pos+1}"
}

solve_for_line() {
    local line=$1
    local digits=$2
    local c=""
    for i in $(seq $((digits-1)) 0); do
        read greatest line < <(max_digit_pos_cut $line $i)
        c=$c$greatest
    done
    echo $c
}

total=0
while read line; do
    r=$(solve_for_line $line 12)
    total=$(( total + r ))
done

echo $total
#solve_for_line 987654321111111 2
