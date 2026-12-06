import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/option
import gleam/set
import gleam/string
import internal/grid.{type Vec2, Vec2, add2}

pub fn solve_a(input: String) {
  let lights =
    parse(input)
    |> bidirectional

  let candidates = lights |> dict.filter(is_middle) |> dict.keys

  let distances =
    candidates
    |> list.map(fn(key) {
      let neighbours = us_get(lights, key) |> set.to_list
      let dist = distance_to(lights, set.new(), neighbours, 1, is_corner)
      #(key, dist)
    })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> echo

  distances
  |> list.take(1)
}

pub fn solve_b(input: String) {
  // Triangulation
  // Find distance from {1, 2, 3} to 2026
  // Then figure out where the circles overlap based on coordinates of {1,2,3}
  // That's where 2026 is
  let lights =
    parse(input)
    |> bidirectional

  let candidates = ["1", "2", "3"]

  let is_2026 = fn(k: Key, _) { k == "2026" }

  let distances =
    candidates
    |> list.map(fn(key) {
      let neighbours = us_get(lights, key) |> set.to_list
      let dist = distance_to(lights, set.new(), neighbours, 0, is_2026)
      #(key, dist)
    })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> dict.from_list
    |> echo

  let l1 = Vec2(47, 30)
  let l2 = Vec2(29, 59)
  let l3 = Vec2(56, 35)

  let l1_dist =
    us_get(distances, "1")
    |> echo as "l1_dist"
  let l1_border =
    int.range(0, l1_dist + 1, [], fn(cs, dx) {
      let dy = l1_dist - dx
      [
        add2(l1, Vec2(dx, dy)),
        add2(l1, Vec2(-1 * dx, dy)),
        add2(l1, Vec2(dx, -1 * dy)),
        add2(l1, Vec2(-1 * dx, -1 * dy)),
        ..cs
      ]
    })

  let l2_dist =
    us_get(distances, "2")
    |> echo as "l2_dist"
  let l2_border =
    int.range(-1 * l2_dist, l2_dist + 1, [], fn(cs, dx) {
      let dy = l2_dist - dx
      [
        add2(l2, Vec2(dx, dy)),
        add2(l2, Vec2(-1 * dx, dy)),
        add2(l2, Vec2(dx, -1 * dy)),
        add2(l2, Vec2(-1 * dx, -1 * dy)),
        ..cs
      ]
    })

  let l3_dist =
    us_get(distances, "3")
    |> echo as "l3_dist"
  let l3_border =
    int.range(-1 * l3_dist, l3_dist + 1, [], fn(cs, dx) {
      let dy = l3_dist - dx
      [
        add2(l3, Vec2(dx, dy)),
        add2(l3, Vec2(-1 * dx, dy)),
        add2(l3, Vec2(dx, -1 * dy)),
        add2(l3, Vec2(-1 * dx, -1 * dy)),
        ..cs
      ]
    })

  l1_border
  |> set.from_list
  |> set.intersection(l2_border |> set.from_list)
  |> set.intersection(l3_border |> set.from_list)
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

fn distance_to(
  lights: Connections,
  seen: set.Set(Key),
  next: List(Key),
  d: Int,
  is_destination: fn(Key, set.Set(Key)) -> Bool,
) -> Int {
  case next {
    [] -> panic as "No Corner Found"
    [n, ..ns] -> {
      let is_seen = set.contains(seen, n)
      let neighbours = us_get(lights, n)
      case is_seen, is_destination(n, neighbours) {
        True, _ -> distance_to(lights, seen, ns, d, is_destination)
        False, True -> d + 1
        False, False ->
          distance_to(
            lights,
            set.insert(seen, n),
            list.append(ns, set.to_list(us_get(lights, n))),
            d + 1,
            is_destination,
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

fn us_get(map: dict.Dict(k, v), key: k) {
  let assert Ok(value) = dict.get(map, key)
  value
}
