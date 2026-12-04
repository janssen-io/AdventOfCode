import gleam/bit_array
import gleam/int
import gleam/list

import internal/barray

const any: Int = 63

const lf: Int = 10

pub fn solve_a(input: String) -> Int {
  input
  |> bit_array.from_string
  |> barray.split_reverse(lf)
  |> list.map(calculate_cycle_size(_, 1))
  |> int.sum
}

pub fn solve_b(input: String) -> Int {
  input
  |> bit_array.from_string
  |> barray.filter(fn(c) { c != lf })
  |> calculate_cycle_size(1)
}

fn calculate_cycle_size(barcode: BitArray, size: Int) -> Int {
  case bit_array.bit_size(barcode) > size, is_cycle_from(barcode, size, 0) {
    True, False -> calculate_cycle_size(barcode, size + 1)
    True, True -> size
    _, _ -> bit_array.bit_size(barcode)
  }
}

pub fn is_cycle_from(barcode: BitArray, size: Int, index: Int) -> Bool {
  case index < size, barcode {
    True, <<letter, rest:bits>> ->
      is_repeating(barcode, size, letter)
      && is_cycle_from(rest, size, index + 1)
    _, _ -> True
  }
}

pub fn is_repeating(barcode: BitArray, size: Int, digit: Int) -> Bool {
  case barcode {
    // empty
    <<>> -> True

    // singletons - not strictly necessary to check separately.
    <<_:int>> if digit == any -> True
    <<c:int>> if c == any -> True
    <<c:int>> if c == digit -> True

    // cycle-able tails
    <<c:int, _:bytes-size(size - 1), tail:bytes>> if digit == any ->
      is_repeating(tail, size, c)

    <<c:int, _:bytes-size(size - 1), tail:bytes>> if c == any ->
      is_repeating(tail, size, digit)

    <<c:int, _:bytes-size(size - 1), tail:bytes>> if c == digit ->
      is_repeating(tail, size, digit)

    // short tails
    <<_:int, _:bytes>> if digit == any -> True
    <<c:int, _:bytes>> if c == any -> True
    <<c:int, _:bytes>> if c == digit -> True

    // No match
    _ -> False
  }
}
