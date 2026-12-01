#!/bin/sh
today=$(date +%d)
source="day$today.hs"
input="inputs/day$today"
aocli get -y 2026 -d $today -o $input

mkdir -p test

if [ ! -e "$source" ]; then
    sed "s/dayXX/day$today/g" skeleton.hs > "$source"
fi
