import aoc_gleam.{with_input}
import day_07
import gleam/string

// Add example tests once the puzzle is available.
pub fn day_07_example_test() {
  use input <- with_input("input/07.example")
  let contents = string.trim(input)
  day_07.solve_a(contents) |> echo as "Example 7A:"
  day_07.solve_b(contents) |> echo as "Example 7B:"
  Nil
}

// Intended to fail on a clean checkout; do not commit answers.
pub fn day_07_input_test() {
  use input <- with_input("input/07.input")
  let contents = string.trim(input)
  day_07.solve_a(contents) |> echo as "Answer 7A:"
  day_07.solve_b(contents) |> echo as "Answer 7B:"
  Nil
}
