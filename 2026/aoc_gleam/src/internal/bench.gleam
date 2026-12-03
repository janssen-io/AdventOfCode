//// Timing helpers for benchmarks. Erlang target only.

import gleam/int
import gleam/list

/// Runs `f` once. Returns its result and the time it took, in microseconds.
pub fn time(f: fn() -> a) -> #(a, Int) {
  let start = now()
  let result = f()
  #(result, now() - start)
}

/// Runs `f` `runs` times (at least once) and returns the fastest time, in microseconds. 
pub fn best_of(runs: Int, f: fn() -> a) -> Int {
  let #(_, first) = time(f)

  use best, _ <- int.range(1, runs, first)
  let #(_, us) = time(f)
  int.min(best, us)
}

/// Runs `f` `runs` times and returns the average time, in microseconds.
pub fn average(runs: Int, f: fn() -> a) -> Int {
  assert runs > 0
  let nums: List(Int) =
    int.range(from: 0, to: runs, with: [], run: fn(times, _) {
      list.prepend(times, time(f).1)
    })
  int.sum(nums) / runs
}

// Gleam compiles the `Microsecond` constructor to the Erlang atom
// `microsecond`, so this is `erlang:monotonic_time(microsecond)`.
@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: TimeUnit) -> Int

type TimeUnit {
  Microsecond
}

fn now() -> Int {
  monotonic_time(Microsecond)
}
