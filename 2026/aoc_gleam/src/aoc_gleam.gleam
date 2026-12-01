import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/pair
import gleam/result
import gleam/string
import simplifile

pub fn main() -> Result(String, simplifile.FileError) {
  use contents <- result.try(simplifile.read("01.input"))

  let _ =
    contents
    |> string.trim
    |> string.split("\r\n")
    |> count
    |> top(3)
    |> dict.keys()
    |> echo
    |> list.map(int.parse)
    |> sequence
    |> result.map(int.product)
    |> echo

  Ok("Done")
}

pub fn count(lines: List(String)) -> Dict(String, Int) {
  lines
  |> list.fold(dict.new(), fn(acc, line) {
    dict.upsert(acc, line, fn(count) {
      case count {
        Some(c) -> c + 1
        None -> 1
      }
    })
  })
}

pub fn top(counts: Dict(String, Int), n: Int) -> Dict(String, Int) {
  counts
  |> dict.to_list
  |> list.sort(fn(a, b) { int.compare(pair.second(a), pair.second(b)) })
  |> list.take(n)
  |> dict.from_list
}

pub fn sequence(list: List(Result(Int, a))) -> Result(List(Int), a) {
  list
  |> list.fold(Ok(list.new()), fn(acc, item) {
    case acc {
      Ok(acc_list) ->
        case item {
          Ok(value) -> Ok(list.append(acc_list, [value]))
          Error(e) -> Error(e)
        }
      error -> error
    }
  })
}
