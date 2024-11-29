# Advent of Code 2024 Solutions
## Z Cater

This is my list of solutions for Advent of Code 2024 in Haskell. The `src/` folder contains my code for each day, as well as a template day (in case a file is deleted) and a `Main.hs` to handle grabbing data and passing it to the correct day. The `data/` folder has been omitted from this repository, as it contains my personal inputs, but follows an organization scheme of `dayXX[-SUFFIX].txt` (e.g. `day04.txt`, `day17-b.txt`).

Run a given day's code using `. run ARGS` or `cabal run -v0 aoc23 -- ARGS`. The arguments are a space-delimited list of numbers, optionally followed by a `-SUFFIX` to note a specific file should be used rather than the main one. For example, `. run 4 17-b 23` would run days 4, 17, and 23, with the file `day17-b.txt` being used as the second input.

This setup is based on the work of Martinsos for [AOC 2023](https://github.com/Martinsos/aoc-2023-haskell-template), with some bits of my own added. It has only been tested with GHC 9.4.8 and Cabal 3.10.3.0.
