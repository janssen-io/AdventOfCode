// Add day 02 tests when its implementation and example are available.

import day_02
import gleam/result
import gleam/string
import simplifile

pub fn day_02_example_test() {
  assert day_02.solve("obbvb") == #(16, 0)
  assert day_02.solve("roygbv") == #(11, 0)
  assert day_02.solve("vbgyor") == #(30, 0)
  assert day_02.solve("vvvvvv") == #(35, 0)
}

pub fn day_01_example_test() {
  let assert Ok(contents) =
    simplifile.read("input/02.input") |> result.map(string.trim)
  assert day_02.solve(contents) == #(186_276, 193_050)
}
