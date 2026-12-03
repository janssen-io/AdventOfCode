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
// 4. Skipping trees too far right. A tree B that would push corner C below the map is skipped.
//    That one is a skip, not a stop, so those trees are still walked over.
// 5. Less overhead per step. There's no in_range closure call on every step, no sort, and no set
//    to build.

import gleam/int
import gleam/list
import gleam/string

pub fn solve_a(program: String) -> Int {
  solve(program, False)
}

pub fn solve_b(program: String) -> Int {
  solve(program, True)
}

fn solve(program: String, rotated: Bool) -> Int {
  let lines = string.split(program, "\n")
  let stride = case lines {
    [first, ..] -> string.byte_size(first) + 1
    [] -> 1
  }
  let grid = Grid(<<program:utf8>>, stride, list.length(lines) - 1, rotated)
  // Each row holds the x of its trees, largest first.
  let rows = list.map(lines, fn(line) { tree_xs(<<line:utf8>>, 0, []) })
  count_rows(grid, rows, 0, 0)
}

type Grid {
  Grid(bytes: BitArray, stride: Int, max_y: Int, rotated: Bool)
}

fn tree_xs(line: BitArray, x: Int, acc: List(Int)) -> List(Int) {
  case line {
    <<"#", rest:bytes>> -> tree_xs(rest, x + 1, [x, ..acc])
    <<_, rest:bytes>> -> tree_xs(rest, x + 1, acc)
    _ -> acc
  }
}

fn count_rows(grid: Grid, rows: List(List(Int)), y: Int, acc: Int) -> Int {
  case rows {
    [] -> acc
    [row, ..below] ->
      count_rows(grid, below, y + 1, count_row(grid, row, rows, y, acc))
  }
}

// A = (ax, y) is the topmost corner; B is a tree to its right, dy rows down.
fn count_row(
  grid: Grid,
  row: List(Int),
  rows: List(List(Int)),
  y: Int,
  acc: Int,
) -> Int {
  case row {
    [] -> acc
    [ax, ..rest] -> {
      // dy <= ax keeps D inside the left edge; dx >= 1 keeps C above the bottom.
      let max_dy = case grid.rotated {
        True -> int.min(ax, grid.max_y - y - 1)
        False -> 0
      }
      count_row(
        grid,
        rest,
        rows,
        y,
        count_b_rows(grid, ax, y, rows, 0, max_dy, acc),
      )
    }
  }
}

fn count_b_rows(
  grid: Grid,
  ax: Int,
  ay: Int,
  rows: List(List(Int)),
  dy: Int,
  max_dy: Int,
  acc: Int,
) -> Int {
  case rows {
    [row, ..below] if dy <= max_dy ->
      count_b_rows(
        grid,
        ax,
        ay,
        below,
        dy + 1,
        max_dy,
        count_bs(grid, ax, ay, dy, ax + grid.max_y - ay - dy, row, acc),
      )
    _ -> acc
  }
}

// Row is largest-x first: skip B's that push C off the bottom, stop at dx <= 0.
fn count_bs(
  grid: Grid,
  ax: Int,
  ay: Int,
  dy: Int,
  max_bx: Int,
  row: List(Int),
  acc: Int,
) -> Int {
  case row {
    [bx, ..rest] if bx > max_bx -> count_bs(grid, ax, ay, dy, max_bx, rest, acc)
    [bx, ..rest] if bx > ax -> {
      let dx = bx - ax
      let acc = case
        is_tree(grid, ax - dy, ay + dx) && is_tree(grid, bx - dy, ay + dy + dx)
      {
        True -> acc + 1
        False -> acc
      }
      count_bs(grid, ax, ay, dy, max_bx, rest, acc)
    }
    _ -> acc
  }
}

// The bounds above keep x in 0..width, so the offset never lands on a newline.
fn is_tree(grid: Grid, x: Int, y: Int) -> Bool {
  let offset = y * grid.stride + x
  case grid.bytes {
    <<_:bytes-size(offset), "#", _:bytes>> -> True
    _ -> False
  }
}
