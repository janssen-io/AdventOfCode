import day_01
import gleam/string
import simplifile

pub fn day_01_example_test() {
  let assert Ok(contents) = simplifile.read("input/01.example")
  assert day_01.solve(contents) == #(186_276, 193_050)
  assert day_01.solve(string.replace(contents, "\n", "\r\n"))
    == #(186_276, 193_050)
}
