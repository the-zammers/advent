#!/bin/bash

year=2025
day=${1:-1}
printf -v padded "%02d" $day
srcurl="https://adventofcode.com/$year/day/$day/input"
cookie="$(cat $XDG_CONFIG_HOME/keys/aoc.txt)"
testurl=""

srcfile="$year/Day$padded.hs"
inputfile="data/$year/day$padded.txt"
testfile="data/$year/day$padded-a.txt"

if [ ! -e "$srcfile" ]; then                                                                                
    echo "Generating source file: ($srcfile)"
    cp "$year/Template.hs" "$srcfile"                                                                          
    sed -i "s/XY/$padded/g" "$srcfile"                                                                    
fi

if [ ! -e "$inputfile" ]; then
    echo "Retrieving input file: ($inputfile)"
    curl "$srcurl" --compressed -H "Cookie: $cookie" > "$inputfile"
    cat "$inputfile" | head | cut -c1-70
fi

if [ ! -e "$testfile" ]; then
    if [ -z "$testurl" ]; then
        echo "Please provide test case: ($testfile)"
        readarray -t arr
        printf "%s\n" "${arr[@]}" > "$testfile"
    else
        echo "Retrieving test file: ($testfile)"
        curl "$testurl" --compressed > "$testfile"
        cat "$testfile" | head | cut -c1-70
    fi
fi
