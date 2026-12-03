import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/order
import gleam/pair
import gleam/string

pub fn solve_a(program: String) -> Int {
  let grid = create_grid(string.split(program, "\n"), dict.new())
  let size = get_size(grid)

  use total, x <- int.range(0, size.0, with: 0)
  use total, y <- int.range(0, size.1, with: total)
  use total, distance <- int.range(1, size.0 - x + 1, with: total)
  case is_square(grid, x, y, distance) {
    True -> total + 1
    False -> total
  }
}

fn is_square(grid, x, y, distance) -> Bool {
  case is_tree(grid, x, y) {
    True -> {
      let tr = is_tree(grid, x + distance, y)
      let bl = is_tree(grid, x, y + distance)
      let br = is_tree(grid, x + distance, y + distance)
      case tr, bl, br {
        True, True, True -> True
        _, _, _ -> False
      }
    }
    False -> False
  }
}

fn is_tree(grid, x, y) -> Bool {
  case dict.get(grid, #(x, y)) {
    Ok("#") -> True
    _ -> False
  }
}

fn get_size(grid: dict.Dict(#(Int, Int), String)) -> #(Int, Int) {
  let assert Ok(range) =
    dict.keys(grid)
    |> list.max(fn(a, b) {
      case int.compare(a.0, b.0) {
        order.Eq -> int.compare(a.1, b.1)
        otherwise -> otherwise
      }
    })

  range
}

pub fn solve_b(program: String) -> Int {
  solve_a(program)
}

fn create_grid(lines: List(String), grid) -> dict.Dict(#(Int, Int), String) {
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
