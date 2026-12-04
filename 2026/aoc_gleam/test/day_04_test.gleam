import day_04
import gleam/bit_array
import gleam/result
import gleam/string
import simplifile

const roygbv = <<"roygbv?">>

fn at(map: BitArray, at: Int) -> Int {
  let assert <<_:bytes-size(at), c:int, _:bytes>> = map
  c
}

pub fn day_04_repeat_test() {
  let code = "rgbrgbrgb" |> bit_array.from_string
  assert day_04.is_repeating(code, 3, at(roygbv, 0))
  assert day_04.is_repeating(code, 6, at(roygbv, 0))
  assert day_04.is_repeating(code, 2, at(roygbv, 0)) == False
  assert day_04.is_repeating(code, 20, at(roygbv, 0))
}

pub fn day_04_cycle_test() {
  let code = "rgbrgbrgb" |> bit_array.from_string
  assert day_04.is_cycle_from(code, 3, 0) == True
  assert day_04.is_cycle_from(code, 6, 0)
  assert day_04.is_cycle_from(code, 1, 0) == False
  assert day_04.is_cycle_from(code, 2, 0) == False
  assert day_04.is_cycle_from(code, 4, 0) == False

  let code = "?gbr?brg?" |> bit_array.from_string
  assert day_04.is_cycle_from(code, 3, 0)
  assert day_04.is_cycle_from(code, 6, 0)
  assert day_04.is_cycle_from(code, 1, 0) == False
  assert day_04.is_cycle_from(code, 2, 0) == False
  assert day_04.is_cycle_from(code, 4, 0) == False

  let code = "rgbr?brg?" |> bit_array.from_string
  assert day_04.is_cycle_from(code, 3, 0)
  assert day_04.is_cycle_from(code, 6, 0)
  assert day_04.is_cycle_from(code, 1, 0) == False
  assert day_04.is_cycle_from(code, 2, 0) == False
  assert day_04.is_cycle_from(code, 4, 0) == False
}

pub fn day_04_example_test() {
  assert day_04.solve_a("rgbrgbrgb") == 3
  assert day_04.solve_a("rg?rgbr?b") == 3
  assert day_04.solve_a("?????????") == 1
  assert day_04.solve_a("rgbrgbrgb\nrgba????rgba") == 7

  let multi =
    "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"
    |> string.trim
  assert day_04.solve_a(multi) == 16
}

// pub fn day_04_b_example_test() {
//   todo
// }

// Intended to fail on clean checkout
// Intended to not assert anything, only used to get answers
pub fn day_04_input_test() {
  let assert Ok(contents) =
    simplifile.read("input/04.input")
    |> result.map(string.trim)

  // do not commit answer
  day_04.solve_a(contents) |> echo
  day_04.solve_b(contents) |> echo
}
