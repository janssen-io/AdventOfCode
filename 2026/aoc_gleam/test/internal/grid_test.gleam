import gleam/result
import internal/grid
import internal/vec2.{Vec2}

pub fn grid_test() {
  let m = grid.parse("012345\n6789AB")

  assert grid.get(m, Vec2(0, 0)) == Ok("0")
  assert grid.get(m, Vec2(0, 1)) == Ok("6")
  assert grid.get(m, Vec2(5, 1)) == Ok("B")
  assert grid.get(m, Vec2(0, 2)) |> result.is_error
  assert grid.get(m, Vec2(6, 0)) |> result.is_error
}
