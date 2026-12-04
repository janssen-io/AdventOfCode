import day_01
import gleam/string
import simplifile

pub fn day_01_a_example_test() {
  let assert Ok(contents) = simplifile.read("input/01.example")
  assert day_01.solve_a(contents) == 186_276
  assert day_01.solve_a(string.replace(contents, "\n", "\r\n")) == 186_276
}

pub fn day_01_b_example_test() {
  let assert Ok(contents) = simplifile.read("input/01.example")
  assert day_01.solve_b(contents) == 193_050
  assert day_01.solve_b(string.replace(contents, "\n", "\r\n")) == 193_050
}
