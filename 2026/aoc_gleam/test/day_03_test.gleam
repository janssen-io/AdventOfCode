// Add day 02 tests when its implementation and example are available.

import day_03
import gleam/result
import gleam/string
import simplifile

pub fn day_03_example_test() {
  assert day_03.solve_a("#.#.#\n.....\n#.#.#\n.....\n#.#.#") == 5
  assert day_03.solve_a("#####\n#####\n#####\n#####\n#####") == 30
}

pub fn day_03_b_example_test() {
  assert day_03.solve_b(".#...\n....#\n.....\n#....\n...#.") == 1
  assert day_03.solve_b(
      "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..",
    )
    == 6
  assert day_03.solve_b(
      "#######\n#######\n#######\n#######\n#######\n#######\n#######",
    )
    == 196
}

// Intended to fail on clean checkout
// Intended to not assert anything, only used to get answers
pub fn day_03_input_test() {
  let assert Ok(contents) =
    simplifile.read("input/03.input")
    |> result.map(string.trim)

  // do not commit answer
  day_03.solve_a(contents) |> echo
  day_03.solve_b(contents) |> echo
}
