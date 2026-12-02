import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{None, Some}
import gleam/order.{type Order}
import gleam/result
import gleam/string
import simplifile

pub fn main() -> Result(String, simplifile.FileError) {
  use contents <- result.try(simplifile.read("02.input"))
  let #(a, b) = solve(contents)

  io.println("Part 1: " <> int.to_string(a))
  io.println("Part 2: " <> int.to_string(b))

  Ok("Done")
}

pub fn solve(program: String) -> #(Int, Int) {
  let waypoints =
    "roygbv"
    |> string.to_graphemes
    |> list.index_map(fn(p, i) { #(p, i) })

  let steps = program |> string.to_graphemes

  let #(a, _) = walk(waypoints, steps)
  let #(b, _) = walk(waypoints, sort(waypoints, steps) |> echo)

  #(a, b)
}

pub fn walk(waypoints: List(#(String, Int)), steps: List(String)) {
  use #(count, index), step <- list.fold(steps, #(0, 0))
  let assert Ok(#(_, next)) = list.find(waypoints, fn(tup) { tup.0 == step })
  let distance = case next - index {
    // 6 = length of "roygbv"
    x if x < 0 -> x + 6
    0 -> 6
    y -> y
  }
  #(count + distance, next)
}

pub fn sort(waypoints: List(#(String, Int)), steps: List(String)) {
  let ranks =
    "rvbgyo"
    |> string.to_graphemes
    |> list.index_map(fn(p, i) { #(p, i) })
    |> dict.from_list

  list.sort(steps, fn(a, b) {
    let assert Ok(a_rank) = dict.get(ranks, a)
    let assert Ok(b_rank) = dict.get(ranks, b)
    int.compare(a_rank, b_rank)
  })
}
