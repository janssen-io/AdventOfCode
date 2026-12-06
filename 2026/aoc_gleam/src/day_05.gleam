import gleam/bit_array
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import internal/barray

const zero = 48

pub type Button {
  Num(n: Int)
  Oct
  Map(from: Int, to: Int)
  Mul(with: Int)
  Div(by: Int)
  Del
}

pub fn solve_a(input: String) {
  let assert Ok(Ok(nums)) =
    input
    |> bit_array.from_string
    |> parse([])
    |> list.repeat(4)
    |> list.flatten
    |> fn(r) {
      let threes = list.combinations(r, 3) |> list.flat_map(list.permutations)
      let twos = list.combinations(r, 2) |> list.flat_map(list.permutations)
      let ones = list.combinations(r, 1)
      list.flatten([threes, twos, ones])
    }
    |> list.map(eval(_, False))
    |> list.try_map(bit_array.to_string)
    |> result.map(list.try_map(_, int.parse))

  nums |> list.unique
}

pub fn solve_b(input: String) {
  // check what numbers you can reach 1 step from 0
  // save numbers in Set
  // check what numbers you can reach 1 step from (numbers in set)
  // save new numbers in Set
  // Repeat until set size is stable

  let buttons = parse(bit_array.from_string(input), [])
  let cache = set.new() |> set.insert(<<"0">>)

  let assert Ok(nums) =
    recurse_cache(buttons, cache, 0)
    |> set.to_list
    |> list.map(barray.unsafe_string)
    |> list.try_map(int.parse)
  nums
}

fn recurse_cache(
  buttons: List(Button),
  cache: Set(BitArray),
  previous_size: Int,
) {
  echo previous_size as "Cache Size"
  let current_size = set.size(cache)
  case current_size > previous_size {
    True -> recurse_cache(buttons, update_cache(buttons, cache), current_size)
    False -> cache
  }
}

pub fn update_cache(
  buttons: List(Button),
  cache: Set(BitArray),
) -> Set(BitArray) {
  use cache1, display <- set.fold(cache, cache)
  use cache2, button <- list.fold(buttons, cache1)
  let new = press(button, display)
  let width = bit_array.byte_size(new)
  case width <= 4 {
    True -> set.insert(cache2, press(button, display))
    False -> cache2
  }
}

pub fn solve_b_inverse_lossy(input: String) {
  // too low: 35521928
  let buttons = parse(bit_array.from_string(input), [])
  {
    use acc, candidate <- int.range(0, 10_000, dict.new())
    echo candidate
    let display = candidate |> int.to_string |> bit_array.from_string
    let next = list.map(buttons, fn(b) { #(display, b) })
    let result = reaches_zero(buttons, next, acc)
    dict.insert(acc, candidate, result)
  }
  |> dict.filter(fn(_, reaches) { reaches })
  |> dict.keys
}

pub fn reaches_zero(
  buttons: List(Button),
  next: List(#(BitArray, Button)),
  knowns: dict.Dict(Int, Bool),
) {
  case next {
    [] -> False
    [#(display, button), ..q] -> {
      let r = press_inverse(button, display)
      let s = bit_array.byte_size(r) <= 4
      let is_seen =
        barray.unsafe_string(display)
        |> int.parse
        |> result.try(fn(c) { dict.get(knowns, c) })

      // echo #(display, button, r)
      case is_seen, r, s {
        Ok(candidate), _, _ -> candidate
        _, <<"0">>, _ -> {
          //   echo #(display, button, "DONE")
          True
        }
        _, new, True if new != display -> {
          //   echo #(display, button, new)
          reaches_zero(
            buttons,
            list.append(q, list.map(buttons, fn(b) { #(new, b) })),
            knowns,
          )
        }
        _, _, _ -> reaches_zero(buttons, q, knowns)
      }
    }
  }
}

pub fn parse(input: BitArray, buttons: List(Button)) {
  case input {
    <<" ", tail:bytes>> -> parse(tail, buttons)
    <<"[oct]", tail:bytes>> -> parse(tail, [Oct, ..buttons])
    <<"[bksp]", tail:bytes>> -> parse(tail, [Del, ..buttons])
    <<"[", n:int, "]", tail:bytes>> -> parse(tail, [Num(n - zero), ..buttons])
    <<"[/", n:int, "]", tail:bytes>> -> parse(tail, [Div(n - zero), ..buttons])
    <<"[*", n:int, "]", tail:bytes>> -> parse(tail, [Mul(n - zero), ..buttons])
    <<"[", a:int, "->", b:int, "]", tail:bytes>> ->
      parse(tail, [Map(a - zero, b - zero), ..buttons])
    _ -> buttons
  }
}

pub fn eval(buttons: List(Button), inverse: Bool) -> BitArray {
  let result = do_eval(<<"0">>, buttons, inverse)
  //   echo #(buttons, result)
  result
}

fn do_eval(
  display: BitArray,
  buttons: List(Button),
  inverse: Bool,
) -> BitArray {
  case inverse, buttons {
    _, [] -> display
    False, [b, ..bs] -> {
      do_eval(press(b, display), bs, inverse)
    }
    True, [b, ..bs] -> {
      do_eval(press_inverse(b, display), bs, inverse)
    }
  }
}

pub fn press(button: Button, output: BitArray) -> BitArray {
  case button {
    Num(n) -> {
      let digit = <<{ n + zero }:int>>
      case output {
        <<"0">> -> digit
        _ -> <<output:bits, digit:bits>>
      }
    }
    Oct -> oct(output)
    Map(from, to) -> replace(from, to, output)
    Mul(with) -> int_do(output, fn(x) { x * with })
    Div(by) -> int_do(output, fn(x) { x / by })
    Del -> int_do(output, fn(x) { x / 10 })
  }
}

pub fn press_inverse(button: Button, output: BitArray) -> BitArray {
  case button {
    Num(n) -> {
      case output, barray.get_slice(output, -1) {
        <<c:int>>, _ if c == n + zero -> <<"0">>
        _, Some(#(init, <<last:int>>)) if last == n + zero -> init
        _, _ -> output
      }
    }
    Oct ->
      case dec(output) {
        Ok(o) -> o
        _ -> output
      }
    Map(from, to) -> replace(to, from, output)
    Mul(with) ->
      case
        maybe_int_do(output, fn(x) {
          case int.remainder(x, with) {
            Ok(0) -> Some(x / with)
            _ -> None
          }
        })
      {
        Some(new) -> new
        None -> output
      }

    // We lose truncated division here
    Div(by) -> int_do(output, fn(x) { x * by })

    // Simply ignoring this is probably not smart...
    // We lose all numbers that might have been reached before a number was deleted.
    Del -> output
  }
}

fn replace(from: Int, to: Int, output: BitArray) -> BitArray {
  barray.map(output, fn(digit: Int) {
    case digit - zero == from {
      True -> to + zero
      False -> digit
    }
  })
}

fn int_do(display: BitArray, map: fn(Int) -> Int) -> BitArray {
  let x = display
  let y = unsafe_int_parse(x)
  let z = map(y)
  z
  |> int.to_string
  |> bit_array.from_string
}

fn maybe_int_do(
  display: BitArray,
  map: fn(Int) -> Option(Int),
) -> Option(BitArray) {
  let x = display
  let y = unsafe_int_parse(x)
  let z = map(y)
  z
  |> option.map(int.to_string)
  |> option.map(bit_array.from_string)
}

fn oct(input: BitArray) -> BitArray {
  input
  |> unsafe_int_parse
  |> int.to_base8
  |> bit_array.from_string
}

fn dec(input: BitArray) -> Result(BitArray, Nil) {
  input
  |> barray.unsafe_string
  |> fn(display) { "0o" <> display }
  |> int.parse
  |> result.map(int.to_string)
  |> result.map(bit_array.from_string)
}

fn unsafe_int_parse(input: BitArray) -> Int {
  let assert Ok(str) = bit_array.to_string(input)
  let assert Ok(num) = int.parse(str)
  num
}
