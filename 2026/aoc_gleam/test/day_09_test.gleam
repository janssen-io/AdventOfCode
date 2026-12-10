import aoc_gleam.{with_input}
import day_09
import gleam/string
import internal/grid
import internal/vec2.{Vec2}

pub fn day_09_example_test() {
  use input <- with_input("input/09.example")
  let contents = string.trim(input)
  day_09.solve_a(contents) |> echo as "Example 09A:"
  day_09.solve_b(contents) |> echo as "Example 09B:"
  Nil
}

// Intended to fail on a clean checkout; do not commit answers.
pub fn day_09_input_test() {
  use input <- with_input("input/09.input")
  let contents = string.trim(input)
  day_09.solve_a(contents) |> echo as "Answer 09A:"
  day_09.solve_b(contents) |> echo as "Answer 09B:"
  Nil
}

pub fn day_09_possibilities_test() {
  assert grid.parse(".")
    |> day_09.possibilities(Vec2(0, 0))
    == []
    as "Single cell cannot connect"

  assert grid.parse("-.-")
    |> day_09.possibilities(Vec2(1, 0))
    == ["-"]
    as "middle of horizontal line must be straight"

  assert grid.parse("|\n.\n.")
    |> day_09.possibilities(Vec2(0, 1))
    == ["|"]
    as "middle of vertical line must be straight"

  assert grid.parse("...\n...\n...")
    |> day_09.possibilities(Vec2(1, 1))
    == ["-", "|", "L", "J", "F", "7"]
    as "Endless possibilities"

  assert grid.parse("...\n...")
    |> day_09.possibilities(Vec2(1, 1))
    == ["-", "L", "J"]
    as "No down"

  assert grid.parse("...\n...")
    |> day_09.possibilities(Vec2(1, 0))
    == ["-", "F", "7"]
    as "No up"

  assert grid.parse("...\n...\n...")
    |> day_09.possibilities(Vec2(0, 1))
    == ["|", "L", "F"]
    as "No left"

  assert grid.parse("...\n...\n...")
    |> day_09.possibilities(Vec2(2, 1))
    == ["|", "J", "7"]
    as "No right"

  assert grid.parse("-.-\n...")
    |> day_09.possibilities(Vec2(1, 0))
    == ["-"]
    as "Straight, despite possibility to go down"

  assert grid.parse("-..\n.L.")
    |> day_09.possibilities(Vec2(1, 0))
    == ["7"]
    as "Corner, despite possibility to go straight"

  assert grid.parse("-..\n...")
    |> day_09.possibilities(Vec2(1, 0))
    == ["-", "7"]
    as "Every shape must connect to the single junction on the left"

  assert grid.parse(".|.\n-.-\n...")
    |> day_09.possibilities(Vec2(1, 1))
    == []
    as "Three required connections cannot fit in a two-opening shape"
}
