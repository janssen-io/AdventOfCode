import day_06
import gleam/result
import gleam/string
import simplifile

pub fn solve_a_example_test() {
  let input =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

  day_06.solve_a(input) |> echo
}

pub fn solve_a_input_test() {
  let assert Ok(input) =
    simplifile.read("input/06.input")
    |> result.map(string.trim)

  //   day_06.solve_a(input) |> echo
  day_06.solve_b(input) |> echo
}
