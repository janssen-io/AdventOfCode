import gleam/dict
import gleam/float
import gleam/int
import gleam/list
import gleam/option
import gleam/result
import gleam/set
import gleam/string
import internal/vec2.{type Vec2, Vec2}

pub fn solve_a(input: String) {
  let lights =
    parse(input)
    |> bidirectional

  let candidates = lights |> dict.filter(is_middle) |> dict.keys

  // grid is a square, so the distance to the center is:
  // walking halfway up and halfway to the right.
  let assert Ok(width) =
    int.square_root(dict.size(lights)) |> result.map(float.truncate)
  let d_to_centre = width / 2 * 2

  candidates
  |> list.find(fn(key) {
    let dist = distance_to(lights, set.new(), [#(key, 0)], is_corner)
    dist == d_to_centre
  })
  |> result.unwrap("ERR")
}

pub fn solve_b(input: String, knowns: dict.Dict(Key, Vec2), target: Key) {
  // Triangulation
  // Find distance from {1, 2, 3} to 2026
  // Then figure out where the circles overlap based on coordinates of {1,2,3}
  // That's where 2026 is
  let lights =
    parse(input)
    |> bidirectional

  let extra_points =
    dict.keys(lights)
    // manually reduced the sample size by experimentation
    // commented, because 2 might not be the answer for every input
    |> list.take(2)
    |> list.map(fn(id) {
      let possible_locations = find_xy(lights, knowns, id) |> set.to_list
      #(id, possible_locations)
    })
    |> list.filter(fn(p) { list.length(p.1) == 1 })
    |> list.map(fn(p) {
      let assert [pos] = p.1
      #(p.0, pos)
    })
    |> dict.from_list

  find_xy(lights, dict.merge(knowns, extra_points), target)
}

pub fn find_xy(
  lights: Connections,
  knowns: dict.Dict(Key, Vec2),
  target: Key,
) -> set.Set(Vec2) {
  let is_target = fn(k: Key, _) { k == target }
  let candidates = dict.keys(knowns)
  let distances = calculate_distances(lights, candidates, is_target)

  let borders =
    knowns
    |> dict.to_list
    |> list.map(fn(item) {
      let #(id, pos) = item
      border_of(pos, us_get(distances, id))
    })

  let assert [head, ..] = borders

  borders
  |> list.map(set.from_list)
  |> list.fold(head |> set.from_list, set.intersection)
}

fn calculate_distances(
  lights: Connections,
  candidates: List(String),
  is_target,
) {
  candidates
  |> list.map(fn(key) { #(key, 0) })
  |> list.map(fn(start) {
    let dist = distance_to(lights, set.new(), [start], is_target)
    #(start.0, dist)
  })
  |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
  |> dict.from_list
}

/// Get coordinates of the border of the circle
pub fn border_of(centre: Vec2, radius: Int) -> List(Vec2) {
  int.range(0, radius + 1, [], fn(border, dx) {
    // manhattan distance
    let dy = radius - dx
    [
      // top right
      vec2.add(centre, Vec2(dx, dy)),
      // top left
      vec2.add(centre, Vec2(-1 * dx, dy)),
      // bottom right
      vec2.add(centre, Vec2(dx, -1 * dy)),
      // bottom left
      vec2.add(centre, Vec2(-1 * dx, -1 * dy)),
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
    [] -> panic as "Destination not found"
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

fn is_middle(_: Key, others: set.Set(Key)) {
  set.size(others) == 4
}

fn is_corner(_: Key, others: set.Set(Key)) {
  set.size(others) == 2
}

fn us_get(map: dict.Dict(String, v), key: String) {
  case dict.get(map, key) {
    Ok(value) -> value
    _ -> panic as { "Unknown key: " <> key }
  }
}
