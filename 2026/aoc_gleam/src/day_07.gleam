import gleam/dict
import gleam/list
import gleam/option.{None, Some}
import gleam/string
import internal/grid.{type Vec2, Vec2, add2, div, mul, vec2_parse, vec2_show}

pub fn solve_a(input: String) -> String {
  let map = parse(input)
  let route = sort_topo(map)
  let solution = walk(map, route) |> echo
  let assert At(p) = us_get(solution, shovel)
  vec2_show(p)
}

pub fn solve_b(input: String) -> Int {
  todo
}

const shovel = "SHOVEL"

pub type Key =
  String

pub type Map =
  dict.Dict(Key, Loc)

pub type Loc {
  At(Vec2)
  Rel(Vec2, Key)
  Between(Key, Key)
}

fn parse(input: String) -> Map {
  input
  |> string.split("\n")
  |> list.fold(dict.new(), fn(acc, line) {
    case string.split(line, " ") {
      [id, "is", "at", xy] -> dict.insert(acc, id, At(vec2_parse(xy)))
      [id, "is", "between", a, "and", b] -> dict.insert(acc, id, Between(a, b))
      [id, "is", xy, "from", b] -> dict.insert(acc, id, Rel(vec2_parse(xy), b))
      _ -> acc
    }
  })
}

fn sort_topo(map: Map) {
  do_sort_topo(map, shovel, [shovel])
}

fn do_sort_topo(map: Map, start: Key, route: List(Key)) -> List(Key) {
  case dict.get(map, start) {
    Error(_) -> panic as { "Unknown location: " <> start }
    Ok(At(_)) -> route
    Ok(Between(a, b)) ->
      do_sort_topo(map, a, [a])
      |> list.append(do_sort_topo(map, b, [b, ..route]))
    Ok(Rel(_, b)) -> do_sort_topo(map, b, [b, ..route])
    _ -> route
  }
}

fn walk(map: Map, route: List(Key)) {
  use new_map, loc <- list.fold(route, map)
  dict.upsert(new_map, loc, fn(key) {
    case key {
      Some(a) ->
        case a {
          At(xy) -> At(xy)
          Rel(xy, d) -> {
            let assert At(p) = us_get(new_map, d)
            At(add2(p, xy))
          }
          Between(c, d) -> {
            let assert At(p) = us_get(new_map, c)
            let assert At(q) = us_get(new_map, d)
            let delta = div(add2(p, q), 2)
            At(delta)
          }
        }
      _ -> panic as { "Location on Route not on Map: " <> loc }
    }
  })
}

fn us_get(map: dict.Dict(Key, v), key: Key) -> v {
  case dict.get(map, key) {
    Error(_) -> panic as { "Key not found: " <> key }
    Ok(val) -> val
  }
}
