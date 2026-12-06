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
    |> list.map(fn(key) { #(key, 0) })
    |> list.map(fn(start) {
      let dist = distance_to(lights, set.new(), [start], is_corner)
      #(start.0, dist)
    })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> echo

  distances
  |> list.take(1)
}

pub fn solve_b(input: String, knowns: List(Vec2), target: Key) {
  // Triangulation
  // Find distance from {1, 2, 3} to 2026
  // Then figure out where the circles overlap based on coordinates of {1,2,3}
  // That's where 2026 is
  let lights =
    parse(input)
    |> bidirectional

  let candidates = ["1", "2", "3"]
  let is_target = fn(k: Key, _) { k == target }

  let distances =
    candidates
    |> list.map(fn(key) { #(key, 0) })
    |> list.map(fn(start) {
      let dist = distance_to(lights, set.new(), [start], is_target)
      #(start.0, dist)
    })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> dict.from_list
    |> echo

  let assert [l1, l2, l3] = knowns
  let l1_border = border_of(l1, us_get(distances, "1"))
  let l2_border = border_of(l2, us_get(distances, "2"))
  let l3_border = border_of(l3, us_get(distances, "3"))

  l1_border
  |> set.from_list
  |> set.intersection(l2_border |> set.from_list)
  |> set.intersection(l3_border |> set.from_list)
}

/// Get coordinates of the border of the circle
pub fn border_of(centre: Vec2, radius: Int) -> List(Vec2) {
  int.range(0, radius + 1, [], fn(border, dx) {
    // manhattan distance
    let dy = radius - dx
    [
      // top right
      add2(centre, Vec2(dx, dy)),
      // top left
      add2(centre, Vec2(-1 * dx, dy)),
      // bottom right
      add2(centre, Vec2(dx, -1 * dy)),
      // bottom left
      add2(centre, Vec2(-1 * dx, -1 * dy)),
      ..border
    ]
  })
}

pub type Key =
  String

pub type Connections =
  dict.Dict(Key, set.Set(Key))

pub fn parse(input: String) -> Connections {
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

pub fn bidirectional(lights: Connections) -> Connections {
  use lights2, node, children <- dict.fold(lights, lights)
  use lights3, child <- set.fold(children, lights2)
  dict.upsert(lights3, child, fn(other_children) {
    case other_children {
      option.Some(cs) -> set.insert(cs, node)
      _ -> set.from_list([node])
    }
  })
}

pub fn distance_to(
  lights: Connections,
  seen: set.Set(Key),
  next: List(#(Key, Int)),
  is_destination: fn(Key, set.Set(Key)) -> Bool,
) -> Int {
  case next {
    [] -> panic as "No Corner Found"
    [#(n, d), ..ns] -> {
      let is_seen = set.contains(seen, n)
      let neighbours = us_get(lights, n)
      case is_seen, is_destination(n, neighbours) {
        // skip if already seen, this is not the shortest route then.
        True, _ -> distance_to(lights, seen, ns, is_destination)
        // destination found via shortest route.
        False, True -> d
        // destination not found yet, continue with previous candidates first
        False, False ->
          distance_to(
            lights,
            set.insert(seen, n),
            list.append(
              ns,
              us_get(lights, n)
                |> set.to_list
                |> list.map(fn(nx) { #(nx, d + 1) }),
            )
              |> list.sort(fn(a, b) { int.compare(a.1, b.1) }),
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
