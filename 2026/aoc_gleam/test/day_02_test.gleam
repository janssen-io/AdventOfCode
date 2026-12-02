// Add day 02 tests when its implementation and example are available.

import day_02
import gleam/result
import gleam/string
import simplifile

pub fn day_02_example_test() {
  assert day_02.solve_a("obbvb") == 16
  assert day_02.solve_a("roygbv") == 11
  assert day_02.solve_a("vbgyor") == 30
  assert day_02.solve_a("vvvvvv") == 35
}

pub fn day_02_b_example_test() {
  assert day_02.solve_b("vrvbvg") == 33
  assert day_02.solve_b("groovyyoyo") == 55
  assert day_02.solve_b("roygbvroygbvroygbv") == 103
}

// Intended to fail on clean checkout
// Intended to not assert anything, only used to get answers
pub fn day_02_input_test() {
  let assert Ok(contents) =
    simplifile.read("input/02.input")
    |> result.map(string.trim)

  // do not commit answer
  day_02.solve_a(contents) |> echo
  day_02.solve_b(contents) |> echo
}
