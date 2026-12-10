import gleam/deque.{type Deque}
import gleam/list
import gleam/option.{type Option}

pub fn bfs(
  candidates q: Deque(state),
  generator create_next: fn(state) -> List(state),
  termination is_end: fn(state) -> Bool,
  is_seen visited: fn(state) -> Bool,
) -> List(Option(state)) {
  do_search(q, create_next, is_end, visited, deque.pop_front)
}

pub fn dfs(
  candidates q: Deque(state),
  generator create_next: fn(state) -> List(state),
  termination is_end: fn(state) -> Bool,
  is_seen visited: fn(state) -> Bool,
) -> List(Option(state)) {
  do_search(q, create_next, is_end, visited, deque.pop_back)
}

fn do_search(
  q: Deque(state),
  create_next: fn(state) -> List(state),
  is_end: fn(state) -> Bool,
  visited: fn(state) -> Bool,
  pop: fn(Deque(state)) -> Result(#(state, Deque(state)), _),
) -> List(Option(state)) {
  case pop(q) {
    Error(_) -> [option.None]
    Ok(#(current, remaining)) -> {
      let seen = visited(current)
      case seen, !seen && is_end(current) {
        False, True -> [option.Some(current)]
        False, False -> {
          let next =
            create_next(current) |> list.fold(remaining, deque.push_back)
          do_search(next, create_next, is_end, visited, pop)
        }
        True, _ -> do_search(remaining, create_next, is_end, visited, pop)
      }
    }
  }
}
