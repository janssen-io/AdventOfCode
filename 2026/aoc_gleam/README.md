# Advent of Code 2026 in Gleam

My solutions for [Advent of Code 2026](https://adventofcode.com/2026), written
in [Gleam](https://gleam.run). Each day has one module in `src/` and one test
file in `test/`.

## Solved puzzles

| Day | Stars | Part A | Part B | Notes |
|---|---|---|---|---|
| 01 | ⭐⭐ | 0.08 ms | (included in A) | One function solves both parts. |
| 02 | ⭐⭐ | 0.10 ms | 0.79 ms | |
| 03 | ⭐⭐ | 22.52 ms | 66.22 ms | The AI version is 0.19 ms and 4.34 ms. Refer to [day 03 notes](#day-03-notes). |

**Total: 6 stars.**

The times are the fastest of 20 runs on the real input, on my laptop
(Gleam 1.19.2, Erlang/OTP 29). Your times can be different.

### Day 03 notes

Day 03 has two versions:

- `src/day_03.gleam` is my own solution. It is easy to read.
- `src/day_03_ai.gleam` is an AI-optimized version. Part B is approximately 15
  times faster. The comments at the top of the file explain the changes.

## Run the code

The puzzle inputs are not in git. Before you start, put your inputs in
`input/`, with the names `01.input`, `02.input` and so on.

```sh
gleam test  # Run the tests and show the answers.
gleam dev          # Measure every solved day (fastest of 20 runs).
gleam dev 100      # Measure every solved day (fastest of 100 runs).
gleam dev 100 4    # Measure day 4 (fastest of 100 runs).
```

Some tests read a file from `input/`. If the file is not there, the test fails.
This is intentional.

## Measure and profile

- `gleam dev` runs `dev/aoc_gleam_dev.gleam`. It shows the time of each part.
  It uses 20 runs by default. Pass a positive run count to change it. Add a day
  number to run only that day, such as `gleam dev 100 4` for day 4 with 100 runs.
  When you solve a new day, add it to this file and update the table above.
- `src/internal/bench.gleam` has the timing helpers. Use
  `bench.time` for one run and `bench.best_of` for the fastest of many runs.
- To find where the time goes, use the Erlang profiler. Refer to
  [PROFILING.md](PROFILING.md).
