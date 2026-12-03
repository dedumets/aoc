# Input Files

As stated in the [Frequently Asked Questions](https://adventofcode.com/about#faq_copying) section, Advent of Code is free to use, not free to copy, so, to use this repository, you must supply all the puzzle inputs yourself.

The source code in this repository will always point to this directory. Each puzzle gets a directory `{year}/{day}/`, e.g. `2026/01/`:

    {year}/{day}/input.txt                 the main puzzle input
    {year}/{day}/example-{nn}-input.txt    an example input or custom test case
    {year}/{day}/example-{nn}-output.txt   the expected results for that example

Example numbers are zero-padded for sorting. The main input can be automatically downloaded by the [`aoc`](../aoc) shell script's `fetch` command if you set the environment variable `ADVENT_OF_CODE_SESSION` with the contents of your authenticated `session` cookie from the Advent of Code website.

The output files are formatted for use by the [`aoc`](../aoc) shell script's `test` command, separating the result of both parts with a Tab. An unspecified value on either side of the Tab will skip evaluation of that test case:

    1<TAB>2    check both parts
    1<TAB>     check only part 1
    <TAB>2     check only part 2
