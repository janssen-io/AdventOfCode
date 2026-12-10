import gleam/deque.{type Deque}
import gleam/list
import gleam/option.{type Option}
import gleam/set

pub fn bfs(
  current: state,
  q: Deque(state),
  create_next: fn(state) -> List(state),
  is_end: fn(state) -> Bool,
  set_selector: fn(state) -> unique_property,
) -> Option(state) {
  do_search(
    current,
    q,
    create_next,
    is_end,
    set_selector,
    deque.pop_front,
    set.from_list([set_selector(current)]),
  )
}

pub fn dfs(
  current: state,
  q: Deque(state),
  create_next: fn(state) -> List(state),
  is_end: fn(state) -> Bool,
  set_selector: fn(state) -> unique_property,
) -> Option(state) {
  do_search(
    current,
    q,
    create_next,
    is_end,
    set_selector,
    deque.pop_back,
    set.from_list([set_selector(current)]),
  )
}

fn do_search(
  current: state,
  q: Deque(state),
  create_next: fn(state) -> List(state),
  is_end: fn(state) -> Bool,
  set_selector: fn(state) -> unique_property,
  pop: fn(Deque(state)) -> Result(#(state, Deque(state)), _),
  seen: set.Set(unique_property),
) -> Option(state) {
  case is_end(current), set.contains(seen, set_selector(current)), pop(q) {
    True, _, _ -> option.Some(current)
    False, True, Ok(#(next, q2)) ->
      do_search(next, q2, create_next, is_end, set_selector, pop, seen)
    False, _, Error(_) -> option.None
    False, False, Ok(#(next, q2)) -> {
      let new_q =
        create_next(next)
        |> list.fold(q2, deque.push_back)
      let new_seen = set.insert(seen, set_selector(current))
      do_search(next, new_q, create_next, is_end, set_selector, pop, new_seen)
    }
  }
}
