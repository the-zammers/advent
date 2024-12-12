year=2024
day=${1:-1}
printf -v padded "%02d" $day
srcfile="$year/Day$padded.hs"
inputfile="data/$year/day$padded.txt"
testfile="data/$year/day$padded-a.txt"

if [ ! -e "$srcfile" ]; then                                                                                
    echo "Generating source file: ($srcfile)"
    cp "src/Template.hs" "$srcfile"                                                                          
    sed -i "s/XY/$padded/g" "$srcfile"                                                                    
fi

if [ ! -e "$inputfile" ]; then
    echo "Retrieving input file: ($inputfile)"
    curl "https://adventofcode.com/$year/day/$day/input" --compressed -H "Cookie: $(cat $XDG_CONFIG_HOME/keys/aoc.txt)" > "$inputfile"
    cat "$inputfile" | head | cut -c1-70
fi

if [ ! -e "$testfile" ]; then
    echo "Please provide test case: ($testfile)"
    readarray -t arr
    printf "%s\n" "${arr[@]}" > "$testfile"
fi

