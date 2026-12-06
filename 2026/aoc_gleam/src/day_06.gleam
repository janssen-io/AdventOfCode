import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/option
import gleam/set
import gleam/string

pub fn solve_a(input: String) {
  let lights =
    parse(input)
    |> bidirectional

  let candidates = lights |> dict.filter(is_middle) |> dict.keys

  let distances =
    candidates
    |> list.map(fn(key) {
      let neighbours = us_get(lights, key) |> set.to_list
      let dist = distance_to_corner(lights, set.new(), neighbours, 1)
      #(key, dist)
    })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> echo

  distances
  |> list.take(1)
}

pub fn solve_b(input: String) {
  todo
}

pub type Key =
  String

pub type Connections =
  dict.Dict(Key, set.Set(Key))

fn parse(input: String) -> Connections {
  input
  |> string.split("\n")
  |> list.map(fn(line) {
    let assert [node, to] = string.split(line, "-")
    let children =
      string.split(to, ",")
      |> set.from_list

    #(node, children)
  })
  |> dict.from_list
}

fn bidirectional(lights: Connections) -> Connections {
  use lights2, node, children <- dict.fold(lights, lights)
  use lights3, child <- set.fold(children, lights2)
  dict.upsert(lights3, child, fn(other_children) {
    case other_children {
      option.Some(cs) -> set.insert(cs, node)
      _ -> set.from_list([node])
    }
  })
}

fn distance_to_corner(
  lights: Connections,
  seen: set.Set(Key),
  next: List(Key),
  d: Int,
) -> Int {
  case next {
    [] -> panic as "No Corner Found"
    [n, ..ns] -> {
      let is_seen = set.contains(seen, n)
      let neighbours = us_get(lights, n)
      case is_seen, is_corner(n, neighbours) {
        True, _ -> distance_to_corner(lights, seen, ns, d)
        False, True -> d
        False, False ->
          distance_to_corner(
            lights,
            set.insert(seen, n),
            list.append(ns, set.to_list(us_get(lights, n))),
            d + 1,
          )
      }
    }
  }
}

fn show(lights: Connections) {
  io.println("=== SHOW ===")
  dict.each(lights, fn(key, value) {
    io.println(key <> ":" <> string.join(set.to_list(value), ","))
  })
  io.println("=== END ===")
  lights
}

fn is_middle(_: Key, others: set.Set(Key)) {
  set.size(others) == 4
}

fn is_edge(_: Key, others: set.Set(Key)) {
  set.size(others) == 3
}

fn is_corner(_: Key, others: set.Set(Key)) {
  set.size(others) == 2
}

fn us_get(map: dict.Dict(Key, set.Set(Key)), key: Key) {
  let assert Ok(value) = dict.get(map, key)
  value
}
