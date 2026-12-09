import aoc_gleam.{with_input}
import day_09
import gleam/string

pub fn day_09_example_test() {
  use input <- with_input("input/09.example")
  let contents = string.trim(input)
  day_09.solve_a(contents) |> echo as "Example 09A:"
  day_09.solve_b(contents) |> echo as "Example 09B:"
  Nil
}

// Intended to fail on a clean checkout; do not commit answers.
pub fn day_09_input_test() {
  use input <- with_input("input/09.input")
  let contents = string.trim(input)
  day_09.solve_a(contents) |> echo as "Answer 09A:"
  day_09.solve_b(contents) |> echo as "Answer 09B:"
  Nil
}
