//// Benchmarks solved parts: `gleam run [RUNS] [DAY]`.

import argv
import day_01
import day_02
import day_03
import day_03_ai
import day_04
import day_05
import day_06
import day_07
import day_08
import day_09
import gleam/dict
import gleam/float
import gleam/int
import gleam/io
import gleam/option
import gleam/string
import internal/bench
import internal/vec2.{Vec2}
import simplifile

const default_runs = 20

pub fn main() -> Nil {
  let arguments = argv.load().arguments
  let runs = parse_runs(arguments)
  let day = parse_day(arguments)
  io.println("Fastest of " <> int.to_string(runs) <> " runs:")
  case day {
    option.Some(day) -> run_day(day, runs)
    option.None -> {
      run_day(1, runs)
      run_day(2, runs)
      run_day(3, runs)
      run_day(4, runs)
      run_day(5, runs)
      run_day(6, runs)
      run_day(7, runs)
      run_day(8, runs)
      run_day(9, runs)
    }
  }
}

fn run_day(day: Int, runs: Int) -> Nil {
  case day {
    1 ->
      with_input("input/01.example", fn(input) {
        report("Day 01 A", runs, fn() { day_01.solve_a(input) })
        report("Day 01 B", runs, fn() { day_01.solve_b(input) })
      })
    2 ->
      with_input("input/02.input", fn(input) {
        report("Day 02 A", runs, fn() { day_02.solve_a(input) })
        report("Day 02 B", runs, fn() { day_02.solve_b(input) })
      })
    3 ->
      with_input("input/03.input", fn(input) {
        report("Day 03 A", runs, fn() { day_03.solve_a(input) })
        report("Day 03 B", runs, fn() { day_03.solve_b(input) })
        report("Day 03 A (AI)", runs, fn() { day_03_ai.solve_a(input) })
        report("Day 03 B (AI)", runs, fn() { day_03_ai.solve_b(input) })
      })
    4 ->
      with_input("input/04.input", fn(input) {
        report("Day 04 A", runs, fn() { day_04.solve_a(input) })
        report("Day 04 B", runs, fn() { day_04.solve_b(input) })
      })
    5 ->
      with_input("input/05.input", fn(input) {
        report("Day 05 A", runs, fn() { day_05.solve_a(input) })
        report("Day 05 B", runs, fn() { day_05.solve_b(input) })
      })
    6 ->
      with_input("input/06.input", fn(input) {
        report("Day 06 A", runs, fn() { day_06.solve_a(input) })
        report("Day 06 B", runs, fn() {
          day_06.solve_b(
            input,
            dict.from_list([
              #("1", Vec2(47, 30)),
              #("2", Vec2(29, 59)),
              #("3", Vec2(56, 35)),
            ]),
            "2026",
          )
        })
      })
    7 ->
      with_input("input/07.input", fn(input) {
        report("Day 07 A", runs, fn() { day_07.solve_a(input) })
        // report("Day 07 B", runs, fn() { day_07.solve_b(input) })
      })
    8 ->
      with_input("input/08.input", fn(input) {
        report("Day 08 A", runs, fn() { day_08.solve_a(input) })
        report("Day 08 B", runs, fn() { day_08.solve_b(input) })
      })
    9 ->
      with_input("input/09.input", fn(input) {
        report("Day 09 A", runs, fn() { day_09.solve_a(input) })
        report("Day 09 B", runs, fn() { day_09.solve_b(input) })
      })
    _ -> io.println("Unknown day. Available days: 1, 2, 3, 4, 5, 6, 7, 8.")
  }
}

fn parse_runs(arguments: List(String)) -> Int {
  case arguments {
    [first, ..] ->
      case int.parse(first) {
        Ok(count) if count > 0 -> count
        _ -> default_runs
      }
    [] -> default_runs
  }
}

fn parse_day(arguments: List(String)) -> option.Option(Int) {
  case arguments {
    [_, day, ..] -> parse_positive_int(day)
    _ -> option.None
  }
}

fn parse_positive_int(value: String) -> option.Option(Int) {
  case int.parse(value) {
    Ok(number) if number > 0 -> option.Some(number)
    _ -> option.None
  }
}

// Puzzle inputs are not in git, so a missing file is skipped, not a crash.
pub fn with_input(path: String, run: fn(String) -> Nil) -> Nil {
  case simplifile.read(path) {
    Ok(input) -> run(string.trim(input))
    Error(_) -> io.println(path <> " not found, skipped")
  }
}

fn report(label: String, runs: Int, solve: fn() -> a) -> Nil {
  let ms = int.to_float(bench.best_of(runs, solve)) /. 1000.0
  io.println(
    label <> ": " <> float.to_string(float.to_precision(ms, 4)) <> " ms",
  )
}
