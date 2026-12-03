import gleam/list
import gleam/set
import gleam/string

pub fn solve_a(program: String) -> Int {
  let grid = create_grid(string.split(program, "\n"))
  use grand_total, tree <- set.fold(grid, from: 0)

  let other_trees = set.filter(grid, fn(t) { t.0 > tree.0 && t.1 == tree.1 })
  use count, other_tree <- set.fold(other_trees, from: grand_total)

  count + is_square(grid, tree, other_tree)
}

pub fn solve_b(program: String) -> Int {
  let grid = create_grid(string.split(program, "\n"))
  use grand_total, tree <- set.fold(grid, from: 0)

  let other_trees = set.filter(grid, fn(t) { t.0 > tree.0 && t.1 >= tree.1 })
  use count, other_tree <- set.fold(other_trees, from: grand_total)

  count + is_square(grid, tree, other_tree)
}

fn is_square(
  grid: set.Set(#(Int, Int)),
  tree_a: #(Int, Int),
  tree_b: #(Int, Int),
) -> Int {
  let dx = tree_b.0 - tree_a.0
  let dy = tree_b.1 - tree_a.1

  case
    is_tree(grid, tree_a.0 + dx - dy, tree_a.1 + dy + dx)
    && is_tree(grid, tree_a.0 - dy, tree_a.1 + dx)
  {
    True -> 1
    False -> 0
  }
}

fn is_tree(grid: set.Set(#(Int, Int)), x: Int, y: Int) -> Bool {
  set.contains(grid, #(x, y))
}

fn create_grid(lines: List(String)) -> set.Set(#(Int, Int)) {
  let gs =
    lines
    |> list.map(string.to_graphemes)

  use grid, chars, y <- list.index_fold(gs, set.new())
  use grid, char, x <- list.index_fold(chars, grid)
  case char {
    "#" -> set.insert(grid, #(x, y))
    _ -> grid
  }
}
