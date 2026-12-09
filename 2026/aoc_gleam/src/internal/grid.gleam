import gleam/int
import gleam/list
import gleam/result
import gleam/string

/// Fast implementation of a text-based grid as often seen in AoC.
pub type Grid {
  Grid(map: BitArray, width: Int, height: Int)
}

pub type Vec2 {
  Vec2(x: Int, y: Int)
}

pub type Vec3 {
  Vec3(x: Int, y: Int, z: Int)
}

pub fn add2(a: Vec2, b: Vec2) {
  Vec2(a.x + b.x, a.y + b.y)
}

pub fn mul(a: Vec2, multiplier: Int) {
  Vec2(a.x * multiplier, a.y * multiplier)
}

pub fn div(a: Vec2, divider: Int) {
  Vec2(a.x / divider, a.y / divider)
}

/// Parse a Vec2 from a string in the format of "x,y"
pub fn vec2_parse(xy: String) {
  let assert [a, b] = string.split(xy, ",")
  let assert Ok(x) = int.parse(a)
  let assert Ok(y) = int.parse(b)
  Vec2(x, y)
}

/// Convert a Vec2 to a string in the format of "x,y"
pub fn vec2_show(xy: Vec2) {
  let Vec2(x, y) = xy
  int.to_string(x) <> "," <> int.to_string(y)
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

pub fn get(grid: Grid, p: Vec2) -> Result(String, String) {
  let offset = p.y * { grid.width + 1 } + p.x
  case grid.map {
    <<_:bytes-size(offset), "\n", _:bytes>> -> Error("Newline not part of grid")
    <<_:bytes-size(offset), char, _:bytes>> -> {
      string.utf_codepoint(char)
      |> result.map(fn(points) { string.from_utf_codepoints([points]) })
      |> result.replace_error(
        "Item at (" <> vec2_show(p) <> ") is not a string",
      )
    }
    _ -> Error(int.to_string(offset) <> " (" <> vec2_show(p) <> ") too large.")
  }
}

pub fn set(grid: Grid, p: Vec2, value: String) -> Result(Grid, String) {
  let offset = p.y * { grid.width + 1 } + p.x
  case grid.map {
    <<_:bytes-size(offset), "\n", _:bytes>> -> Error("Cannot replace newline")
    <<prefix:bytes-size(offset), _, suffix:bytes>> ->
      Ok(Grid(..grid, map: <<prefix:bits, value:utf8, suffix:bits>>))
    _ -> Error("Position not on grid")
  }
}

pub fn on(grid: Grid, p: Vec2) -> Bool {
  p.x >= 0 && p.x < grid.width && p.y >= 0 && p.y < grid.height
}
