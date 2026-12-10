import gleam/int
import gleam/string

pub type Vec2 {
  Vec2(x: Int, y: Int)
}

pub fn add(a: Vec2, b: Vec2) {
  Vec2(a.x + b.x, a.y + b.y)
}

pub fn mul(a: Vec2, multiplier: Int) {
  Vec2(a.x * multiplier, a.y * multiplier)
}

pub fn div(a: Vec2, divider: Int) {
  Vec2(a.x / divider, a.y / divider)
}

/// Parse a Vec2 from a string in the format of "x,y"
pub fn parse(xy: String) -> Vec2 {
  let assert [a, b] = string.split(xy, ",")
  let assert Ok(x) = int.parse(a)
  let assert Ok(y) = int.parse(b)
  Vec2(x, y)
}

/// Convert a Vec2 to a string in the format of "x,y"
pub fn show(xy: Vec2) {
  let Vec2(x, y) = xy
  int.to_string(x) <> "," <> int.to_string(y)
}
