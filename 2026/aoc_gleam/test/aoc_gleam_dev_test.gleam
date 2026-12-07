import aoc_gleam_dev
import gleam/string
import simplifile

pub fn scaffold_test() {
  let root = "build/scaffold_test"
  let assert Ok(Nil) = simplifile.create_directory(root)
  let assert Ok(Nil) = simplifile.create_directory(root <> "/src")
  let assert Ok(Nil) = simplifile.create_directory(root <> "/test")
  let assert Ok(Nil) = simplifile.create_directory(root <> "/input")

  aoc_gleam_dev.scaffold(7, root)
  let source = root <> "/src/day_07.gleam"
  let test_path = root <> "/test/day_07_test.gleam"
  let example = root <> "/input/07.example"
  let input = root <> "/input/07.input"
  let assert Ok(solution) = simplifile.read(source)
  let assert Ok(tests) = simplifile.read(test_path)
  assert string.contains(solution, "pub fn solve_a(")
  assert string.contains(solution, "pub fn solve_b(")
  assert string.contains(tests, "import day_07")
  assert string.contains(tests, "input/07.input")
  assert string.contains(tests, "day_07.solve_a(contents)")
  assert string.contains(tests, "day_07.solve_b(contents)")
  let assert Ok("") = simplifile.read(input)

  let assert Ok(Nil) = simplifile.delete_file(source)
  let assert Ok(Nil) = simplifile.delete_file(test_path)
  let assert Ok(Nil) = simplifile.delete_file(example)
  let assert Ok(Nil) = simplifile.delete_file(input)
  let assert Ok([]) = simplifile.read_directory(root <> "/src")
  let assert Ok([]) = simplifile.read_directory(root <> "/test")
  let assert Ok([]) = simplifile.read_directory(root <> "/input")
  let assert Ok(Nil) = simplifile.delete(root <> "/src")
  let assert Ok(Nil) = simplifile.delete(root <> "/test")
  let assert Ok(Nil) = simplifile.delete(root <> "/input")
  let assert Ok([]) = simplifile.read_directory(root)
  let assert Ok(Nil) = simplifile.delete(root)
}
