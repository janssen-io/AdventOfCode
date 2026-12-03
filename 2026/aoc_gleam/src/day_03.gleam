import gleam/list
import gleam/set
import gleam/string

type Point {
  Point(x: Int, y: Int)
}

type Forest =
  set.Set(Point)

pub fn solve_a(input: String) -> Int {
  count_squares(parse(input), fn(a, b) { b.y == a.y })
}

pub fn solve_b(input: String) -> Int {
  count_squares(parse(input), fn(a, b) { b.y >= a.y })
}

fn count_squares(forest: Forest, b_allowed: fn(Point, Point) -> Bool) -> Int {
  use total, a <- set.fold(forest, from: 0)
  let candidates = set.filter(forest, fn(b) { b.x > a.x && b_allowed(a, b) })
  use total, b <- set.fold(candidates, from: total)
  case is_square(forest, a, b) {
    True -> total + 1
    False -> total
  }
}

fn is_square(forest: Forest, a: Point, b: Point) -> Bool {
  let side = b.x - a.x
  let tilt = b.y - a.y
  let c = Point(b.x - tilt, b.y + side)
  let d = Point(a.x - tilt, a.y + side)
  set.contains(forest, c) && set.contains(forest, d)
}

fn parse(input: String) -> Forest {
  use forest, line, y <- list.index_fold(string.split(input, "\n"), set.new())
  use forest, char, x <- list.index_fold(string.to_graphemes(line), forest)
  case char {
    "#" -> set.insert(forest, Point(x, y))
    _ -> forest
  }
}
