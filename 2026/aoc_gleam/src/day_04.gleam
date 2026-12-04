import gleam/bit_array
import gleam/int
import gleam/list
import gleam/string

const wild: Int = 63

pub fn solve_a(input: String) -> Int {
  let cost =
    input
    |> string.trim
    |> string.split("\n")
    |> list.map(bit_array.from_string)
    |> list.map(calculate_cycle_size(_, 1))
    |> int.sum

  cost
}

pub fn solve_b(input: String) -> Int {
  let cost =
    input
    |> string.trim
    |> string.split("\n")
    |> string.join("")
    |> bit_array.from_string
    |> calculate_cycle_size(1)

  cost
}

fn calculate_cycle_size(barcode: BitArray, size: Int) -> Int {
  case bit_array.bit_size(barcode) > size, is_cycle(barcode, size) {
    True, True -> size
    True, False -> calculate_cycle_size(barcode, size + 1)
    _, _ -> bit_array.bit_size(barcode)
  }
}

pub fn is_cycle(barcode: BitArray, size: Int) -> Bool {
  is_cycle_from(barcode, size, 0)
}

fn is_cycle_from(barcode: BitArray, size: Int, index: Int) -> Bool {
  case index < size, barcode {
    True, <<letter, rest:bits>> ->
      is_first_repeating(barcode, size, letter, True)
      && is_cycle_from(rest, size, index + 1)
    _, _ -> True
  }
}

pub fn is_first_repeating(
  barcode: BitArray,
  size: Int,
  digit: Int,
  acc: Bool,
) -> Bool {
  case barcode {
    // empty
    <<>> -> acc
    // singletons
    <<_:int>> if digit == wild -> acc
    <<c:int>> if c == wild -> acc
    <<c:int>> if c == digit -> acc

    // cycle-able tails
    <<c, _:bytes-size(size - 1), tail:bytes>> if digit == wild ->
      is_first_repeating(tail, size, c, acc)

    <<c, _:bytes-size(size - 1), tail:bytes>> if c == wild ->
      is_first_repeating(tail, size, digit, acc)

    <<c, _:bytes-size(size - 1), tail:bytes>> if c == digit ->
      is_first_repeating(tail, size, digit, acc)

    // short tails
    <<c, _:bytes>> if c == wild -> acc
    <<c, _:bytes>> if c == digit -> acc
    <<_, _:bytes>> if digit == wild -> acc

    // No match
    _ -> False
  }
}
