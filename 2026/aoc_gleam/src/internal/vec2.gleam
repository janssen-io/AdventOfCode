import gleam/int
import gleam/string

pub type Vec2 {
  Vec2(x: Int, y: Int)
}

/// 0, -1
pub const up = Vec2(0, -1)

/// 0, 1
pub const down = Vec2(0, 1)

/// 1, 0
pub const right = Vec2(1, 0)

/// -1, 0
pub const left = Vec2(-1, 0)

pub fn add(a: Vec2, b: Vec2) {
  Vec2(a.x + b.x, a.y + b.y)
}

pub fn sub(p: Vec2, q: Vec2) {
  Vec2(p.x - q.x, p.y - q.y)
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
