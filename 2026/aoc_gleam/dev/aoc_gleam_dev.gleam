//// Benchmarks every solved part on its input: `gleam dev`.

import day_01
import day_02
import day_03
import day_03_ai
import day_04
import gleam/float
import gleam/int
import gleam/io
import gleam/string
import internal/bench
import simplifile

const runs = 20

pub fn main() -> Nil {
  io.println("Fastest of " <> int.to_string(runs) <> " runs:")
  with_input("input/01.example", fn(input) {
    report("Day 01 A", fn() { day_01.solve_a(input) })
    report("Day 01 B", fn() { day_01.solve_b(input) })
  })
  with_input("input/02.input", fn(input) {
    report("Day 02 A", fn() { day_02.solve_a(input) })
    report("Day 02 B", fn() { day_02.solve_b(input) })
  })
  with_input("input/03.input", fn(input) {
    report("Day 03 A", fn() { day_03.solve_a(input) })
    report("Day 03 B", fn() { day_03.solve_b(input) })
    report("Day 03 A (AI)", fn() { day_03_ai.solve_a(input) })
    report("Day 03 B (AI)", fn() { day_03_ai.solve_b(input) })
  })
  with_input("input/04.input", fn(input) {
    report("Day 04 A", fn() { day_04.solve_a(input) })
    report("Day 04 B", fn() { day_04.solve_b(input) })
  })
}

// Puzzle inputs are not in git, so a missing file is skipped, not a crash.
fn with_input(path: String, run: fn(String) -> Nil) -> Nil {
  case simplifile.read(path) {
    Ok(input) -> run(string.trim(input))
    Error(_) -> io.println(path <> " not found, skipped")
  }
}

fn report(label: String, solve: fn() -> a) -> Nil {
  let ms = int.to_float(bench.best_of(runs, solve)) /. 1000.0
  io.println(
    label <> ": " <> float.to_string(float.to_precision(ms, 2)) <> " ms",
  )
}
