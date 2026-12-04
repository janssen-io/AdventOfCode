// I asked AI to optimize day_03.gleam using the Erlang profiler.
// This resulted in a speed up from ~50ms to 2.2ms
// The core optimizations:
//
// 1. Faster lookups. "Is there a tree at (x, y)?" used to go through set.contains,
//    which passes through four function layers. Now it's one byte read from the raw input.
//    Lookups went from about 48% of the time to about 22%.
// 2. Skipping trees to the left without touching them.
//    This answers your question:
//    * Old: one flat list sorted by (y, x). In each later row, the trees left of A come before
//           the trees right of A. So the loop had to step over every one of them and reject it
//           with b.0 > a.0. That made 690k steps, and only 268k of them passed.
//    * New: each row is its own list, rightmost tree first. The loop walks right to left and stops
//           at the first tree with bx ≤ ax, so trees on the left are never visited. Row-walking
//           steps dropped to 336k.
// 3. A tighter row limit. You already stopped going down when dy > x (D would fall off the left
//    edge); that part is the same. It now also stops when the square would go past the bottom
//    (dy ≤ maxY - y - 1).
// 4. Less overhead per step. There's no in_range closure call on every step, no sort, and no set
//    to build.

import gleam/int
import gleam/list
import gleam/string

pub fn solve_a(input: String) -> Int {
  count_squares(input, tilted: False)
}

pub fn solve_b(input: String) -> Int {
  count_squares(input, tilted: True)
}

type Point {
  Point(x: Int, y: Int)
}

// `map` is the raw input, used for "is there a tree here?" lookups.
// `rows` holds each row's tree x's, rightmost first.
type Forest {
  Forest(map: BitArray, width: Int, height: Int, rows: List(List(Int)))
}

// Every square is counted once, from its top corner A.
fn count_squares(input: String, tilted tilted: Bool) -> Int {
  let forest = parse(input)
  use total, row, y <- list.index_fold(forest.rows, 0)

  let rows_from_here = list.drop(forest.rows, y)
  use total, x <- list.fold(row, total)

  total + count_squares_from(forest, Point(x, y), rows_from_here, tilted)
}

// Corner B is `tilt` rows below A and to its right; `side` is its x-distance.
// Corners go clockwise: A (top), B (right), C (bottom), D (left).
fn count_squares_from(
  forest: Forest,
  a: Point,
  rows_from_a: List(List(Int)),
  tilted: Bool,
) -> Int {
  // Tilting moves D left by `tilt`, so it can't exceed a.x.
  let max_tilt = case tilted {
    True -> int.min(a.x, forest.height - a.y - 2)
    False -> 0
  }
  use count, row, tilt <- list.index_fold(
    list.take(rows_from_a, max_tilt + 1),
    0,
  )
  // Rightmost first, so stop as soon as B is no longer right of A.
  use count, bx <- list.fold_until(row, count)
  case bx > a.x {
    False -> list.Stop(count)
    True ->
      case is_square(forest, a, Point(bx, a.y + tilt)) {
        True -> list.Continue(count + 1)
        False -> list.Continue(count)
      }
  }
}

fn is_square(forest: Forest, a: Point, b: Point) -> Bool {
  let side = b.x - a.x
  let tilt = b.y - a.y
  let c = Point(b.x - tilt, b.y + side)
  let d = Point(a.x - tilt, a.y + side)
  is_tree(forest, c) && is_tree(forest, d)
}

// Row y starts at byte y * (width + 1): each earlier row ends in a newline.
// Points below the map run past the end of the input and aren't trees.
fn is_tree(forest: Forest, p: Point) -> Bool {
  let offset = p.y * { forest.width + 1 } + p.x
  case forest.map {
    <<_:bytes-size(offset), "#", _:bytes>> -> True
    _ -> False
  }
}

fn parse(input: String) -> Forest {
  let lines = string.split(input, "\n")
  let width = case lines {
    [first, ..] -> string.byte_size(first)
    [] -> 0
  }
  Forest(
    map: <<input:utf8>>,
    width:,
    height: list.length(lines),
    rows: list.map(lines, tree_xs),
  )
}

fn tree_xs(line: String) -> List(Int) {
  tree_xs_loop(<<line:utf8>>, 0, [])
}

fn tree_xs_loop(line: BitArray, x: Int, xs: List(Int)) -> List(Int) {
  case line {
    <<"#", rest:bytes>> -> tree_xs_loop(rest, x + 1, [x, ..xs])
    <<_, rest:bytes>> -> tree_xs_loop(rest, x + 1, xs)
    _ -> xs
  }
}
