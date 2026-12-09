import gleam/int
import gleam/list
import gleam/result
import internal/grid.{type Vec2, Vec2}

pub fn solve_a(input: String) -> Int {
  let solved =
    grid.parse(input)
    |> fn(pcb) { fixpoint(update_grid, pcb, grid.eq) }
    |> cost_pcb
}

pub fn solve_b(input: String) -> Int {
  todo
}

fn fixpoint(f: fn(a) -> a, value: a, eq: fn(a, a) -> Bool) {
  let updated = f(value)
  case eq(value, updated) {
    True -> updated
    False -> fixpoint(f, updated, eq)
  }
}

fn update_grid(pcb: grid.Grid) -> grid.Grid {
  use pcb1, x <- int.range(0, pcb.width, pcb)
  use pcb2, y <- int.range(0, pcb.height, pcb1)
  update(pcb2, Vec2(x, y))
}

fn update(pcb: grid.Grid, pos: Vec2) -> grid.Grid {
  let assert [t, r, d, l] =
    [Vec2(0, -1), Vec2(1, 0), Vec2(0, 1), Vec2(-1, 0)]
    |> list.map(fn(offset) { grid.get(pcb, grid.add2(offset, pos)) })
    |> list.map(fn(current) { result.unwrap(current, "#") })
    |> list.index_map(fn(item, index) { get_type(item, index) })

  let assert Ok(this) = grid.get(pcb, pos)

  case this, t, d, r, l {
    ".", Block, _, Block, _ -> "7"
    ".", Block, _, _, Block -> "F"
    ".", _, Block, Block, _ -> "J"
    ".", _, Block, _, Block -> "L"
    ".", Block, Block, _, _ -> "-"
    ".", _, _, Block, Block -> "|"
    ".", Junction, _, Junction, _ -> "L"
    ".", Junction, _, _, Junction -> "J"
    ".", _, Junction, Junction, _ -> "F"
    ".", _, Junction, _, Junction -> "7"
    ".", Junction, Junction, _, _ -> "|"
    ".", _, _, Junction, Junction -> "-"
    other, _, _, _, _ -> other
  }
  |> fn(new) { grid.set(pcb, pos, new) }
  |> result.unwrap(pcb)
}

type Type {
  Junction
  Block
  Unknown
}

// JL7F
fn get_type(item: String, dir: Int) -> Type {
  case item, dir {
    "#", _ -> Block
    "J", 0 | "J", 3 -> Block
    "L", 0 | "L", 1 -> Block
    "7", 2 | "7", 3 -> Block
    "F", 2 | "F", 1 -> Block
    "|", 1 | "|", 3 -> Block
    "-", 0 | "-", 2 -> Block
    "J", 1 | "J", 2 -> Junction
    "L", 2 | "L", 3 -> Junction
    "7", 0 | "7", 1 -> Junction
    "F", 0 | "F", 3 -> Junction
    "|", 0 | "|", 2 -> Junction
    "-", 1 | "-", 3 -> Junction
    _, _ -> Unknown
  }
}

fn cost_pcb(pcb: grid.Grid) {
  use c1, x <- int.range(0, pcb.width, 0)
  use c2, y <- int.range(0, pcb.height, c1)
  c2 + cost_at(pcb, x, y)
}

fn cost(char: String) -> Int {
  case char {
    "|" -> 2
    "-" -> 3
    "F" -> 5
    "7" -> 7
    "L" -> 11
    "J" -> 13
    _ -> 0
  }
}

fn cost_at(pcb: grid.Grid, x: Int, y: Int) -> Int {
  let assert Ok(char) = grid.get(pcb, grid.Vec2(x, y))
  let cost = cost(char) * { 1 + y + x * 1000 }
  cost
}
