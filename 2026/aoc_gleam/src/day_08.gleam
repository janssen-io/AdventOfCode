import gleam/float
import gleam/int
import gleam/list
import gleam/result
import gleam/string

pub fn solve_a(input: String) -> String {
  let gen = parse(input)

  use phrase, index <- int.range(gen.start - 1, gen.start - 1 + gen.length, "")
  // use phrase, index <- int.range(0, 20, "")
  phrase <> unsafe_at(gen.seed, phrase_index(gen, index))
}

// n rows    = n(n+1)/2 items
// item at i=9 = n(n+1)/2 >= 9 
//             = n^2 + n - 18 >= 0
//           ==== quadratic formula, n > 0, i > 0 ====
//           n = ceil: -1 +/- sqrt(1 - 4 * -18)] / 2
//           n = ceil: [-1 +/- sqrt(1 + 4 * 2i)] / 2
//           n = ceil: [-1 + sqrt(1 + 8i)] / 2
//           i = 9 -> n = ceil(3.77) = 4
// row 4 = 4 5 6 7 (len(row(x) = x)
// i of column = i - (n-1)(n - 1 + 1) / 2
//             = 9 - 3 * 4 / 2 = 6   
//             = 3
// index of string = reverse(row)[3] = [7, 6, 5, 4] = 5         
fn total(num_rows: Int) -> Int {
  num_rows * { num_rows + 1 } / 2
}

/// Solves the quadratic formula: n(n+1)/2 >= index ==> n^2 + n - 2 * index >= 0
fn row_from_index(index: Int) -> Int {
  let a = 1.0
  let b = 1.0
  let c = int.to_float(index) *. -2.0
  let assert Ok(sqrt) = float.square_root(b -. 4.0 *. a *. c)

  { -1.0 *. b +. sqrt } /. 2.0
  |> float.ceiling
  |> float.truncate
}

/// Calculate the index in the seed based on the (0-based) phrase index
fn phrase_index(gen: Gen, index: Int) -> Int {
  case index < gen.seed_length {
    True -> index
    False -> {
      // triangle_index, row and column are 1-based
      let triangle_index = index - gen.seed_length + 1
      let row = row_from_index(triangle_index)
      let previous_rows_item_count = total(row - 1)
      let column = triangle_index - previous_rows_item_count

      let new_index = case row - 1, column - 1 {
        0, 0 -> 0
        r, c -> {
          // Rows are inverted, so we start from the end and subtract the index
          // e.g. 3rd item in row 4 = [4,5,6,7] 
          //    = 3rd (2nd 0-based) item in [7,6,5,4] 
          //    = (4 + 4 - 1) - (3 - 1) = 5
          // or 0-based = (3 + 3 + 1) - 2 = 5
          // which is also 1-based, so we subtract 1 again.
          // = r + r - c
          let row_start = r + r + 1
          row_start - c - 1
        }
      }

      // echo #(index, triangle_index, row, column, new_index) as "phrase_index"

      phrase_index(gen, new_index)
    }
  }
}

fn unsafe_at(seed: List(String), index: Int) -> String {
  let assert [head, ..] = list.drop(seed, index)
  head
}

pub fn solve_b(input: String) -> String {
  let gen = parse(input)

  use phrase, index <- int.range(
    gen.start - 1 + 100_000_000_000_000,
    gen.start - 1 + 100_000_000_000_000 + gen.length,
    "",
  )
  // use phrase, index <- int.range(0, 20, "")
  phrase <> unsafe_at(gen.seed, phrase_index(gen, index))
}

// 123 1 32 313 3231 31323 233132 1323313 13133231 

//       1
//      2 3
//     1 3 2
//    3 1 3 3
//   1 3 2 3 1

// i i-s  ^  c
// 0 n/a 0: 1

// 1 n/a 1: 2
// 2 n/a 2: 3
// =======
// 3  0  0: 1 - 

// 4  1  2: 3 -
// 5  2  1: 2

// 6  3  4: 3 -
// 7  4  3: 1
// 8  5  2: 3

// 9  6  6: 3 -
//10  7  5: 2
//11  8  4: 3
//12  9  3: 1

//13 10  8: 3 -
//14 11  7: 1

type Gen {
  Gen(seed: List(String), length: Int, start: Int, seed_length: Int)
}

fn parse(in: String) {
  let assert [seed, sstart, slength] =
    in
    |> string.split("\n")
    |> list.map(string.trim)
    |> list.map(string.split(_, ": "))
    |> list.map(fn(key_value) {
      let assert [_, value] = key_value
      value
    })

  let assert Ok(length) = int.parse(slength)
  let assert Ok(start) = int.parse(sstart)

  Gen(
    seed: string.to_graphemes(seed),
    length:,
    start:,
    seed_length: string.length(seed),
  )
}
