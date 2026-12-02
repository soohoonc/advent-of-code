# advent-of-code
It's already the end of the year???

## Clojure

Run a solution with Babashka (`bb`) from the repository root.

```sh
./solve.sh 2026 1 clojure
```

Start with `clojure/2026/day_01.clj`. For day 2, copy it to
`clojure/2026/day_02.clj` and change the namespace to `aoc.y2026.day-02`.
Both part functions receive the full input as a string.

The runner reads `clojure/2026/inputs/01.txt` if it exists. You can place
sample input there or set `AOC_SESSION` in the root `.env` or your shell
to download and cache your puzzle input.
