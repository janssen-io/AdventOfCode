import day_05.{Del, Div, Map, Mul, Num, Oct}
import gleam/list
import gleam/result
import gleam/string
import simplifile

pub fn day_05_button_test() {
  assert day_05.press(Num(2), 1) == 12

  assert day_05.press(Del, 0) == 0
  assert day_05.press(Del, 12) == 1
  assert day_05.press(Del, 36) == 3

  assert day_05.press(Oct, 16) == 20
  assert day_05.press(Oct, 5) == 5
  assert day_05.press(Oct, 173) == 255

  assert day_05.press(Mul(2), 12) == 24
  assert day_05.press(Div(2), 25) == 12

  assert day_05.press(Map(1, 9), 25) == 25
  assert day_05.press(Map(1, 9), 2159) == 2959
}

pub fn day_05_eval_test() {
  let input = day_05.parse(<<"[9] [*3] [oct]">>, []) |> list.reverse
  assert day_05.eval(input) == 33

  let input = day_05.parse(<<"[9] [*3] [bksp]">>, []) |> list.reverse
  assert day_05.eval(input) == 2

  let input = day_05.parse(<<"[9] [*3] [/9]">>, []) |> list.reverse
  assert day_05.eval(input) == 3
}

pub fn day_05_a_example_test() {
  let input = "[9] [*9] [/2] [1->9] [oct] [bksp]"

  assert day_05.solve_a(input) == 4268
}

// Intended to fail on clean checkout
// Intended to not assert anything, only used to get answers
pub fn day_05_input_test() {
  let assert Ok(contents) =
    simplifile.read("input/05.input")
    |> result.map(string.trim)
  // do not commit answer
  day_05.solve_a(contents) |> echo as "A:"
  day_05.solve_b(contents) |> echo as "B:"
}
