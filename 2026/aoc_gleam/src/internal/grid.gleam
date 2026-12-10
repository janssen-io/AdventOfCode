import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/string
import internal/vec2.{type Vec2}

/// Fast implementation of a text-based grid as often seen in AoC.
pub type Grid {
  Grid(map: BitArray, width: Int, height: Int)
}

pub fn parse(input: String) -> Grid {
  let in = input |> string.replace("\r\n", "\n")
  let lines = in |> string.split("\n")
  let width = case lines {
    [first, ..] -> string.byte_size(first)
    [] -> 0
  }
  Grid(map: <<in:utf8>>, width: width, height: list.length(lines))
}

pub fn eq(a: Grid, b: Grid) {
  a.map == b.map
}

pub fn offset(grid: Grid, p: Vec2) {
  p.y * { grid.width + 1 } + p.x
}

pub fn point(grid: Grid, offset: Int) {
  let assert Ok(x) = int.remainder(offset, grid.width + 1)
  let y = offset / grid.height
  vec2.Vec2(x, y)
}

pub fn get(grid: Grid, p: Vec2) -> Result(String, Nil) {
  let offset = offset(grid, p)
  case grid.map {
    <<_:bytes-size(offset), "\n", _:bytes>> -> Error(Nil)
    <<_:bytes-size(offset), char, _:bytes>> -> {
      string.utf_codepoint(char)
      |> result.map(fn(points) { string.from_utf_codepoints([points]) })
    }
    _ -> Error(Nil)
  }
}

pub fn set(grid: Grid, p: Vec2, value: String) -> Result(Grid, String) {
  let offset = p.y * { grid.width + 1 } + p.x
  case grid.map {
    <<_:bytes-size(offset), "\n", _:bytes>> -> Error("Cannot replace newline")
    <<prefix:bytes-size(offset), a, suffix:bytes>> ->
      case <<a>> == <<value:utf8>> {
        True -> Ok(grid)
        False -> Ok(Grid(..grid, map: <<prefix:bits, value:utf8, suffix:bits>>))
      }
    _ -> Error("Position not on grid")
  }
}

pub fn on(grid: Grid, p: Vec2) -> Bool {
  p.x >= 0 && p.x < grid.width && p.y >= 0 && p.y < grid.height
}

pub fn print(grid: Grid) -> Nil {
  use Nil, y <- int.range(0, grid.height, Nil)
  io.println("")
  use Nil, x <- int.range(0, grid.width, Nil)
  let assert Ok(s) = get(grid, vec2.Vec2(x, y))
  io.print(s)
}

pub fn print_t(grid: Grid, translation: dict.Dict(String, String)) -> Nil {
  use Nil, y <- int.range(0, grid.height, Nil)
  io.println("")
  use Nil, x <- int.range(0, grid.width, Nil)
  let assert Ok(s) = get(grid, vec2.Vec2(x, y))
  let assert Ok(s) = dict.get(translation, s) |> result.or(Ok(s))
  io.print(s)
}
