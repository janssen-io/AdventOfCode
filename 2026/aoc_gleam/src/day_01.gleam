import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{None, Some}
import gleam/order.{type Order}
import gleam/pair
import gleam/result
import gleam/string

pub fn solve_a(contents: String) -> Int {
  let lines =
    contents
    |> string.trim
    |> string.split("\n")
    |> list.map(string.trim)

  let assert Ok(a) =
    lines
    |> count
    |> top(3, fn(a, b) { int.compare(b, a) })
    |> dict.keys
    |> list.try_map(int.parse)
    |> result.map(int.product)

  a
}

pub fn solve_b(contents: String) -> Int {
  let lines =
    contents
    |> string.trim
    |> string.split("\n")
    |> list.map(string.trim)

  let assert Ok(b) =
    lines
    |> count
    |> top(3, fn(a, b) { int.compare(a, b) })
    |> dict.keys
    |> list.try_map(int.parse)
    |> result.map(int.product)

  b
}

pub fn count(lines: List(String)) -> Dict(String, Int) {
  use acc, line <- list.fold(lines, dict.new())
  use count <- dict.upsert(acc, line)
  case count {
    Some(c) -> c + 1
    None -> 1
  }
}

pub fn top(
  counts: Dict(String, Int),
  n: Int,
  compare: fn(Int, Int) -> Order,
) -> Dict(String, Int) {
  counts
  |> dict.to_list
  |> list.sort(fn(a, b) { compare(pair.second(a), pair.second(b)) })
  |> list.take(n)
  |> dict.from_list
}
