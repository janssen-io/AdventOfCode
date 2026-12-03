import gleam/dict
import gleam/io
import gleam/list
import gleam/string

pub fn solve_a(program: String) -> Int {
  let grid = create_grid(string.split(program, "\n"))

  let trees = dict.filter(grid, fn(_, c) { c == "#" })
  use grand_total, tree <- list.fold(dict.keys(trees), from: 0)

  let other_trees =
    dict.filter(trees, fn(t, _) { t.0 > tree.0 && t.1 == tree.1 })
  use count, other_tree <- list.fold(dict.keys(other_trees), from: grand_total)

  case is_square_b(grid, tree, other_tree) {
    True -> count + 1
    False -> count
  }
}

pub fn solve_b(program: String) -> Int {
  let grid = create_grid(string.split(program, "\n"))

  let trees = dict.filter(grid, fn(_, c) { c == "#" })
  use grand_total, tree <- list.fold(dict.keys(trees), from: 0)

  let other_trees =
    dict.filter(trees, fn(t, _) { t.0 > tree.0 && t.1 >= tree.1 })
  use count, other_tree <- list.fold(dict.keys(other_trees), from: grand_total)

  case is_square_b(grid, tree, other_tree) {
    True -> count + 1
    False -> count
  }
}

fn is_square_b(
  grid: dict.Dict(#(Int, Int), String),
  tree_a: #(Int, Int),
  tree_b: #(Int, Int),
) -> Bool {
  let dx = tree_b.0 - tree_a.0
  let dy = tree_b.1 - tree_a.1

  is_tree(grid, tree_a.0 + dx - dy, tree_a.1 + dy + dx)
  && is_tree(grid, tree_a.0 - dy, tree_a.1 + dx)
}

// .#...
// ....#
// .....
// #....
// ...#.

fn is_tree(grid: dict.Dict(#(Int, Int), String), x: Int, y: Int) -> Bool {
  case dict.get(grid, #(x, y)) {
    Ok("#") -> True
    _ -> False
  }
}

fn create_grid(lines: List(String)) -> dict.Dict(#(Int, Int), String) {
  let gs =
    lines
    |> list.map(string.to_graphemes)

  use grid, chars, y <- list.index_fold(gs, dict.new())
  use grid, char, x <- list.index_fold(chars, grid)
  dict.insert(grid, #(x, y), char)
}

fn debug_grid(grid: dict.Dict(#(Int, Int), String), x: Int, y: Int) -> Nil {
  case dict.get(grid, #(x, y)), x {
    Ok(char), _ -> {
      io.print(char)
      debug_grid(grid, x + 1, y)
    }
    Error(_), 0 -> Nil
    Error(_), _ -> {
      io.println("")
      debug_grid(grid, 0, y + 1)
    }
  }
}
