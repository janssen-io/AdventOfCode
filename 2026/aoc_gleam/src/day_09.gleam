import gleam/bit_array
import gleam/deque
import gleam/dict
import gleam/int
import gleam/io
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/set
import gleam/string
import internal/grid
import internal/search
import internal/vec2.{type Vec2, Vec2}

pub fn solve_a(input: String) -> Int {
  grid.parse(input)
  |> fn(pcb) { fixpoint(update_grid, pcb, grid.eq) }
  |> cost_pcb
}

fn fixpoint(f: fn(a) -> a, value: a, eq: fn(a, a) -> Bool) {
  let updated = f(value)
  case eq(value, updated) {
    True -> updated
    False -> fixpoint(f, updated, eq)
  }
}

fn update_grid(pcb: grid.Grid) -> grid.Grid {
  use pcb1, x <- int.range(0, pcb.width, pcb)
  use pcb2, y <- int.range(0, pcb.height, pcb1)
  update_pcb(pcb2, Vec2(x, y))
}

fn update(pcb: grid.Grid, pos: Vec2) -> String {
  let assert [t, r, d, l] =
    [vec2.up, vec2.right, vec2.down, vec2.left]
    |> list.map(fn(offset) { grid.get(pcb, vec2.add(offset, pos)) })
    |> list.map(fn(current) { result.unwrap(current, "#") })
    |> list.index_map(fn(item, index) { get_type(item, index) })

  let assert Ok(this) = grid.get(pcb, pos)

  case this, t, d, r, l {
    ".", Block, _, Block, _ -> "7"
    ".", Block, _, _, Block -> "F"
    ".", _, Block, Block, _ -> "J"
    ".", _, Block, _, Block -> "L"
    ".", Block, Block, _, _ -> "-"
    ".", _, _, Block, Block -> "|"
    ".", Junction, _, Junction, _ -> "L"
    ".", Junction, _, _, Junction -> "J"
    ".", _, Junction, Junction, _ -> "F"
    ".", _, Junction, _, Junction -> "7"
    ".", Junction, Junction, _, _ -> "|"
    ".", _, _, Junction, Junction -> "-"
    other, _, _, _, _ -> other
  }
}

fn update_pcb(pcb: grid.Grid, pos: Vec2) -> grid.Grid {
  update(pcb, pos)
  |> fn(new) { grid.set(pcb, pos, new) }
  |> result.unwrap(pcb)
}

type Type {
  Junction
  Block
  Unknown
}

// JL7F
fn get_type(item: String, dir: Int) -> Type {
  case item, dir {
    "#", _ -> Block
    "J", 0 | "J", 3 -> Block
    "L", 0 | "L", 1 -> Block
    "7", 2 | "7", 3 -> Block
    "F", 2 | "F", 1 -> Block
    "|", 1 | "|", 3 -> Block
    "-", 0 | "-", 2 -> Block
    "J", 1 | "J", 2 -> Junction
    "L", 2 | "L", 3 -> Junction
    "7", 0 | "7", 1 -> Junction
    "F", 0 | "F", 3 -> Junction
    "|", 0 | "|", 2 -> Junction
    "-", 1 | "-", 3 -> Junction
    _, _ -> Unknown
  }
}

fn cost_pcb(pcb: grid.Grid) {
  use c1, x <- int.range(0, pcb.width, 0)
  use c2, y <- int.range(0, pcb.height, c1)
  c2 + cost_at(pcb, x, y)
}

fn cost(char: String) -> Int {
  case char {
    "|" -> 2
    "-" -> 3
    "F" -> 5
    "7" -> 7
    "L" -> 11
    "J" -> 13
    _ -> 0
  }
}

fn cost_at(pcb: grid.Grid, x: Int, y: Int) -> Int {
  let assert Ok(char) = grid.get(pcb, Vec2(x, y))
  let cost = cost(char) * { 1 + y + x * 1000 }
  cost
}

pub fn solve_b(input: String) -> Int {
  let pcb =
    grid.parse(input)
    |> fn(pcb) { fixpoint(update_grid, pcb, grid.eq) }

  let start = find_start(pcb.map, 0) |> grid.point(pcb, _)
  let prev = case grid.get(pcb, start) {
    Ok("-") | Ok("7") | Ok("J") -> vec2.add(vec2.left, start)
    Ok("|") | Ok("L") -> vec2.add(vec2.up, start)
    Ok("F") -> vec2.add(vec2.right, start)
    Ok(a) -> panic as { "Start is not valid: " <> a }
    _ -> panic
  }

  let assert Ok(map) = bit_array.to_string(pcb.map)
  let remaining = list.length(string.split(map, ".")) - 1
  let init = State(pcb, 1, remaining, prev, start, set.from_list([]))
  let solution =
    search.dfs(
      candidates: deque.from_list([init]),
      generator: gen,
      termination: is_complete,
      is_seen: fn(state) { set.contains(state.seen, state.current) },
    )
  list.map(solution, fn(ss) {
    case ss {
      Some(state) -> {
        print(state)
        io.println("\n")
        echo cost_pcb(state.pcb) as "ANSWER 9B ====>"
      }
      _ -> {
        echo "Nope"
        0
      }
    }
  })
  0
}

type State {
  State(
    pcb: grid.Grid,
    length: Int,
    remaining: Int,
    previous: Vec2,
    current: Vec2,
    seen: set.Set(Vec2),
  )
}

fn is_complete(state: State) -> Bool {
  case state.remaining < 800 {
    True -> echo state.remaining
    False -> state.remaining
  }
  == 0
}

fn print(state: State) -> Nil {
  grid.print_t(
    state.pcb,
    dict.from_list([
      #("#", "x"),
      #("-", "─"),
      #("|", "│"),
      #("F", "┌"),
      #("7", "┐"),
      #("L", "└"),
      #("J", "┘"),
    ]),
  )
  io.println("\n")
}

fn gen(state: State) -> List(State) {
  let states = {
    use next <- option.map(next_pos(state))
    let next_shape = grid.get(state.pcb, next)
    let shapes = case next_shape {
      Ok(".") -> possibilities(state.pcb, next)
      Ok(a) -> [a]
      Error(_) -> []
    }

    let new_seen = set.insert(state.seen, state.current)
    list.map(shapes, fn(shape) {
      use new_pcb <- result.map(grid.set(state.pcb, next, shape))
      State(
        pcb: new_pcb,
        previous: state.current,
        current: next,
        length: state.length + 1,
        remaining: case next_shape {
          Ok(".") -> state.remaining - 1
          _ -> state.remaining
        },
        seen: new_seen,
      )
    })
    |> list.filter(result.is_ok)
    |> list.map(result.lazy_unwrap(_, fn() { panic }))
  }

  case states {
    Some(xs) -> xs
    None -> []
  }
}

fn next_pos(state: State) -> option.Option(Vec2) {
  let assert Ok(shape) = grid.get(state.pcb, state.current)
  let delta = vec2.sub(state.current, state.previous)
  case shape, delta {
    "|", Vec2(0, _) -> vec2.add(state.current, delta) |> Some
    "-", Vec2(_, 0) -> vec2.add(state.current, delta) |> Some
    "F", Vec2(x, y) -> vec2.add(state.current, Vec2(-y, -x)) |> Some
    "J", Vec2(x, y) -> vec2.add(state.current, Vec2(-y, -x)) |> Some
    "L", Vec2(x, y) -> vec2.add(state.current, Vec2(y, x)) |> Some
    "7", Vec2(x, y) -> vec2.add(state.current, Vec2(y, x)) |> Some
    _, _ -> None
  }
}

const rl = #(0b0101, "-")

const tb = #(0b1010, "|")

const tr = #(0b1100, "L")

const tl = #(0b1001, "J")

const br = #(0b0110, "F")

const bl = #(0b0011, "7")

pub fn possibilities(pcb: grid.Grid, pos: Vec2) -> List(String) {
  let dirs = [vec2.up, vec2.right, vec2.down, vec2.left]
  let types =
    dirs
    |> list.map(fn(offset) { grid.get(pcb, vec2.add(offset, pos)) })
    |> list.map(fn(current) { result.unwrap(current, "#") })
    |> list.index_map(fn(item, index) { get_type(item, index) })

  let unblocked =
    list.index_fold(types, 0, fn(sum, dir, idx) {
      sum + int.bitwise_shift_left(unblocked_to_int(dir), 3 - idx)
    })

  let junction =
    list.index_fold(types, 0, fn(sum, dir, idx) {
      sum + int.bitwise_shift_left(junction_to_int(dir), 3 - idx)
    })

  [rl, tb, tr, tl, br, bl]
  |> list.filter(fn(shape) {
    int.bitwise_and(shape.0, unblocked) == shape.0
    && int.bitwise_and(shape.0, junction) == junction
  })
  |> list.map(fn(shape) { shape.1 })
}

fn unblocked_to_int(t: Type) -> Int {
  case t {
    Block -> 0
    _ -> 1
  }
}

fn junction_to_int(t: Type) -> Int {
  case t {
    Junction -> 1
    _ -> 0
  }
}

fn find_start(input: BitArray, offset: Int) -> Int {
  case input {
    <<>> -> panic as "No valid start found"
    <<".", tail:bytes>> | <<"#", tail:bytes>> | <<"\n", tail:bytes>> ->
      find_start(tail, offset + 1)
    _ -> offset
  }
}
