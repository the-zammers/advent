day=${1:-1}
printf -v outfile "data/day%02d.txt" $day
curl "https://adventofcode.com/2024/day/$day/input" --compressed -H "Cookie: $AOC_TOKEN" > "$outfile"
cat "$outfile" | head | cut -c1-70
