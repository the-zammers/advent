# Advent of Code (and similar puzzle sets) Solutions

## Z Cater

This my collection of solutions for previous years of Eric Wastl's [Advent of Code](https://adventofcode.com/) and Martijn van Iersel's [internationalization puzzles](https://i18n-puzzles.com): The top-level folders with year names are that year's Advent of Code solutions, while `i18n/` holds the internationalization puzzle solutions. Most of these are not complete or totally satisfactory sets of solutions.

The `lib/` folder holds my personal utility modules:

- `State` and `Parser`: a homespun state monad transformer and parser combinator built off of it
- `LinAlg`: a safe implementation of vectors and matrices using data type promotion (work in progress - have not properly implemented matrix multiplication, for one thing)
- `Pathing`: a quick implementation of Dijkstra's Algorithm that I fall back on a little bit too often
- `ListUtils` and `ContainerUtils`: a collection of useful functions for working with lists and various data types from the `containers` package
- `Utils`: mini functions with no better place to put them

The `data/` folder has been omitted from this repository, as it contains my personal inputs, but follows an organization scheme of `data/YEAR/dayXX[-SUFFIX].txt` (e.g. `data/2025/day04.txt`, `data/i18n/day17-a.txt`).

Run a given day's code using `. run ARGS` or `cabal run -v0 aoc25 -- ARGS`. The arguments are a space-delimited list of numbers, optionally followed by a `-SUFFIX` to note a specific file should be used rather than the main one. For example, `. run 4 7-b 12` would run AOC 2025's days 4, 7, and 12, with the file `data/2025/day07-b.txt` being used as the second input rather than the standard `data/2025/day07.txt`.

This setup has only been tested with GHC 9.8.4 and Cabal 3.12.1.0. 
