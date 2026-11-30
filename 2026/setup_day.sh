#!/bin/sh
today=$(date +%d)
source="day$today.hs"
input="inputs/day$today"

aocd "$today" > "$input"

if [ ! -e "$source" ]; then
    cp skeleton.hs "$source"
fi
