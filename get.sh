year=2024
day=${1:-1}
printf -v outfile "data/$year/day%02d.txt" $day
curl "https://adventofcode.com/$year/day/$day/input" --compressed -H "Cookie: $AOC_TOKEN" > "$outfile"
cat "$outfile" | head | cut -c1-70
