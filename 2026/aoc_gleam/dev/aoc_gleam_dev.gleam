//// Generates a solution, test, and input scaffold: `gleam dev DAY`.

import argv
import gleam/int
import gleam/io
import gleam/string
import simplifile

pub fn main() -> Nil {
  let day = case argv.load().arguments {
    [argument] ->
      case int.parse(argument) {
        Ok(day) if day >= 1 && day <= 25 -> day
        _ -> panic as "Expected a day from 1 to 25: gleam dev DAY"
      }
    _ -> panic as "Expected a day from 1 to 25: gleam dev DAY"
  }
  scaffold(day, ".")
}

pub fn scaffold(day: Int, root: String) -> Nil {
  let number = int.to_string(day) |> string.pad_start(2, "0")
  let module = "day_" <> number
  let source = root <> "/src/" <> module <> ".gleam"
  let test_path = root <> "/test/" <> module <> "_test.gleam"
  let input = root <> "/input/" <> number <> ".example"
  let example = root <> "/input/" <> number <> ".input"

  // ponytail: checks are not atomic; use exclusive creation for concurrent runs.
  ensure_absent(source)
  ensure_absent(test_path)
  ensure_absent(input)
  ensure_absent(example)

  write(
    source,
    "pub fn solve_a(input: String) -> Int {
  todo
}

pub fn solve_b(input: String) -> Int {
  todo
}
",
  )
  write(test_path, "import aoc_gleam.{with_input}
import " <> module <> "
import gleam/string

pub fn " <> module <> "_example_test() {
  use input <- with_input(\"input/" <> number <> ".example\")
  let contents = string.trim(input)
  " <> module <> ".solve_a(contents) |> echo as \"Example " <> number <> "A:\"
  " <> module <> ".solve_b(contents) |> echo as \"Example " <> number <> "B:\"
  Nil
}

// Intended to fail on a clean checkout; do not commit answers.
pub fn " <> module <> "_input_test() {
  use input <- with_input(\"input/" <> number <> ".input\")
  let contents = string.trim(input)
  " <> module <> ".solve_a(contents) |> echo as \"Answer " <> number <> "A:\"
  " <> module <> ".solve_b(contents) |> echo as \"Answer " <> number <> "B:\"
  Nil
}
")
  write(example, "")
  write(input, "")
  io.println(
    "Created "
    <> source
    <> ", "
    <> test_path
    <> ", "
    <> example
    <> ", and "
    <> input,
  )
}

fn ensure_absent(path: String) -> Nil {
  case simplifile.exists(path, follow_links: False) {
    Ok(False) -> Nil
    Ok(True) -> {
      let message = path <> " already exists; nothing was overwritten"
      panic as message
    }
    Error(error) -> {
      let message = "Could not check " <> path <> ": " <> string.inspect(error)
      panic as message
    }
  }
}

fn write(path: String, contents: String) -> Nil {
  case simplifile.write(path, contents) {
    Ok(Nil) -> Nil
    Error(error) -> {
      let message = "Could not write " <> path <> ": " <> string.inspect(error)
      panic as message
    }
  }
}
