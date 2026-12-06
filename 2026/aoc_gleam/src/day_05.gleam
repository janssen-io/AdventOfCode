import gleam/bit_array
import gleam/int
import gleam/list
import gleam/set.{type Set}
import gleam/string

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
  input
  |> bit_array.from_string
  |> parse([])
  |> list.repeat(3)
  |> list.flatten
  |> fn(r) {
    let threes = list.combinations(r, 3) |> list.flat_map(list.permutations)
    let twos = list.combinations(r, 2) |> list.flat_map(list.permutations)
    let ones = list.combinations(r, 1)
    list.flatten([threes, twos, ones, [[]]])
  }
  |> set.from_list
  |> set.map(eval)
  |> set.to_list
  |> int.sum
}

pub fn solve_b(input: String) {
  // check what numbers you can reach 1 step from 0
  // save numbers in Set
  // check what numbers you can reach 1 step from (numbers in set)
  // save new numbers in Set
  // Repeat until set size is stable

  let buttons = parse(bit_array.from_string(input), [])
  let cache = set.new() |> set.insert(0)

  recurse_cache(buttons, cache, 0)
  |> set.to_list
  |> int.sum
}

fn recurse_cache(buttons: List(Button), cache: Set(Int), previous_size: Int) {
  let current_size = set.size(cache)
  case current_size > previous_size {
    True -> recurse_cache(buttons, update_cache(buttons, cache), current_size)
    False -> cache
  }
}

pub fn update_cache(buttons: List(Button), cache: Set(Int)) -> Set(Int) {
  use cache1, display <- set.fold(cache, cache)
  use cache2, button <- list.fold(buttons, cache1)
  let new = press(button, display)
  case new <= 9999 {
    True -> set.insert(cache2, new)
    False -> cache2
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

pub fn eval(buttons: List(Button)) -> Int {
  do_eval(0, buttons)
}

fn do_eval(display: Int, buttons: List(Button)) -> Int {
  case buttons {
    [] -> display
    [b, ..bs] -> {
      do_eval(press(b, display), bs)
    }
  }
}

pub fn press(button: Button, output: Int) -> Int {
  case button {
    Num(n) -> output * 10 + n
    Oct -> oct(output)
    Map(from, to) -> replace(from, to, output)
    Mul(with) -> output * with
    Div(by) -> output / by
    Del -> output / 10
  }
}

fn replace(from: Int, to: Int, output: Int) -> Int {
  let assert Ok(num) =
    output
    |> int.to_string
    |> string.replace(int.to_string(from), int.to_string(to))
    |> int.parse
  num
}

fn oct(input: Int) -> Int {
  let assert Ok(o) =
    input
    |> int.to_base8
    |> int.parse

  o
}
