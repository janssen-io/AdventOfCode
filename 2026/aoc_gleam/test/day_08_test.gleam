import aoc_gleam.{with_input}
import day_08
import gleam/string

pub fn day_08_example_test() {
  use input <- with_input("input/08.example")
  let contents = string.trim(input)
  day_08.solve_a(contents) |> echo as "Example 08A:"
  day_08.solve_b(contents) |> echo as "Example 08B:"
  Nil
}

// Intended to fail on a clean checkout; do not commit answers.
pub fn day_08_input_test() {
  use input <- with_input("input/08.input")
  let contents = string.trim(input)
  day_08.solve_a(contents) |> echo as "Answer 08A:"
  day_08.solve_b(contents) |> echo as "Answer 08B:"
  Nil
}
