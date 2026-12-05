import gleam/bit_array
import gleam/list

/// Splits the array on the designated integer.
pub fn split(input: BitArray, on: Int) -> List(BitArray) {
  do_split(input, on, [], [])
  |> list.reverse
}

/// Splits the array on the designated integer.
/// 
/// Note: Does not reverse the list to ensure the same order (perf optimisation).
pub fn split_reverse(input: BitArray, on: Int) -> List(BitArray) {
  do_split(input, on, [], [])
}

fn do_split(
  input: BitArray,
  on: Int,
  current: List(BitArray),
  lines: List(BitArray),
) -> List(BitArray) {
  case input {
    <<>> -> {
      let line = bit_array.concat(list.reverse(current))
      [line, ..lines]
    }
    <<byte, tail:bits>> if byte == on -> {
      let line = bit_array.concat(list.reverse(current))
      do_split(tail, on, [], [line, ..lines])
    }
    <<byte, tail:bits>> -> do_split(tail, on, [<<byte>>, ..current], lines)
    _ -> lines
  }
}

/// Only keep items that make the filter predicate true
pub fn filter(input: BitArray, filter predicate: fn(Int) -> Bool) -> BitArray {
  do_filter(input, predicate, <<>>)
}

fn do_filter(input: BitArray, predicate: fn(Int) -> Bool, acc: BitArray) {
  case input {
    <<>> -> acc
    <<c:int, tail:bytes>> ->
      case predicate(c) {
        True -> do_filter(tail, predicate, <<acc:bits, c>>)
        False -> do_filter(tail, predicate, acc)
      }
    o -> {
      echo o
      panic as "unexpected case"
    }
  }
}

/// Only keep items that make the filter predicate true
pub fn map(input: BitArray, filter f: fn(Int) -> Int) -> BitArray {
  do_map(input, f, <<>>)
}

fn do_map(input: BitArray, f: fn(Int) -> Int, acc: BitArray) {
  case input {
    <<>> -> acc
    <<c:int, tail:bytes>> -> do_map(tail, f, <<acc:bits, f(c)>>)
    o -> {
      echo o
      panic as "unexpected case"
    }
  }
}
