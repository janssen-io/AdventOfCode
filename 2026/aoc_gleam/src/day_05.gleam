import gleam/bit_array
import gleam/int
import gleam/list
import gleam/result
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
    |> list.repeat(3)
    |> list.flatten
    |> fn(r) {
      let threes = list.combinations(r, 3) |> list.flat_map(list.permutations)
      let twos = list.combinations(r, 2) |> list.flat_map(list.permutations)
      let ones = list.combinations(r, 1)
      list.flatten([threes, twos, ones])
    }
    |> list.map(eval)
    |> list.try_map(bit_array.to_string)
    |> result.map(list.try_map(_, int.parse))

  nums |> list.unique
}

pub fn solve_b(input: String) {
  todo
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

pub fn eval(buttons: List(Button)) -> BitArray {
  let result = do_eval(<<"0">>, buttons)
  echo #(buttons, result)
  result
}

fn do_eval(display: BitArray, buttons: List(Button)) -> BitArray {
  case buttons {
    [] -> display
    [b, ..bs] -> {
      do_eval(press(b, display), bs)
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

fn oct(input: BitArray) -> BitArray {
  input
  |> unsafe_int_parse
  |> int.to_base8
  |> bit_array.from_string
}

fn unsafe_int_parse(input: BitArray) -> Int {
  let assert Ok(str) = bit_array.to_string(input)
  let assert Ok(num) = int.parse(str)
  num
}
