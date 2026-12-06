import day_06
import gleam/dict
import gleam/list
import gleam/result
import gleam/set
import gleam/string
import internal/grid.{Vec2}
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

  let key = day_06.solve_a(input) |> echo as "Example A"
  assert key == "6"
}

pub fn solve_b_example_test() {
  let input =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

  let result =
    day_06.solve_b(
      input,
      dict.from_list([
        #("1", Vec2(11, 20)),
        #("2", Vec2(10, 22)),
        #("3", Vec2(12, 20)),
      ]),
      "7",
    )
    |> echo as "Example B"

  assert set.from_list([Vec2(12, 22)]) == result
}

pub fn distance_to_test() {
  let input =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

  let lights = day_06.parse(input) |> day_06.bidirectional
  assert 2
    == day_06.distance_to(lights, set.new(), [#("6", 0)], fn(k, _) { k == "2" })
  assert 1
    == day_06.distance_to(lights, set.new(), [#("6", 0)], fn(k, _) { k == "8" })
  assert 1
    == day_06.distance_to(lights, set.new(), [#("6", 0)], fn(k, _) { k == "1" })
}

pub fn border_of_test() {
  let centre = Vec2(10, 12)
  let radius = 4

  let topright = [
    Vec2(14, 12),
    Vec2(13, 13),
    Vec2(12, 14),
    Vec2(11, 15),
    Vec2(10, 16),
  ]
  let topleft = [
    Vec2(6, 12),
    Vec2(7, 13),
    Vec2(8, 14),
    Vec2(9, 15),
    Vec2(10, 16),
  ]
  let bottomleft = [
    Vec2(6, 12),
    Vec2(7, 11),
    Vec2(8, 10),
    Vec2(9, 9),
    Vec2(10, 8),
  ]
  let bottomright = [
    Vec2(14, 12),
    Vec2(13, 11),
    Vec2(12, 10),
    Vec2(11, 9),
    Vec2(10, 8),
  ]
  assert set.from_list(day_06.border_of(centre, radius))
    == set.from_list(
      bottomright
      |> list.append(bottomleft)
      |> list.append(topright)
      |> list.append(topleft),
    )
}

pub fn solve_a_input_test() {
  let assert Ok(input) =
    simplifile.read("input/06.input")
    |> result.map(string.trim)

  day_06.solve_a(input) |> echo as "Answer A:"
  day_06.solve_b(
    input,
    dict.from_list([
      #("1", Vec2(47, 30)),
      #("2", Vec2(29, 59)),
      #("3", Vec2(56, 35)),
    ]),
    "2026",
  )
  |> echo as "Answer B:"
}
