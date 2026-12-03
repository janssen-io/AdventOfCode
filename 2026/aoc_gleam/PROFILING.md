# Profiling Gleam code with tprof

A benchmark tells you *how long* a solution takes. A profiler tells you *where*
that time goes. Erlang/OTP 27 and later include `tprof`, so you do not need to
install anything. It works on Gleam code because Gleam compiles to normal
Erlang modules.

## Quick start

Build the project, then run `tprof` from the Erlang shell:

```sh
gleam build
erl -noshell -pa build/dev/erlang/*/ebin -eval '
{ok, C} = file:read_file("input/03.input"),
I = string:trim(C),
tprof:profile(fun() -> day_03:solve_b(I) end, #{type => call_time}),
halt().'
```

- `-pa build/dev/erlang/*/ebin` adds the compiled modules of this project and
  its dependencies to the code path.
- `day_03:solve_b(I)` is the Gleam function `day_03.solve_b`. Gleam strings
  are Erlang binaries, so you can pass the file contents directly.
- `halt()` stops the Erlang VM when the profile is done.

## Reading the output

`tprof` shows one line per function, with the most expensive function last:

```
FUNCTION                              CALLS  TIME(μs)  PER CALL  [    %]
gleam@set:contains/2                 282503     15908      0.06  [10.75]
day_03:is_square/3                   268750     16847      0.06  [11.38]
day_03:count_pairs/5                 690990     47573      0.07  [32.14]
                                             148014            [100.0]
```

- **CALLS**: how many times the function ran.
- **TIME**: time spent in the function itself, without the functions it calls.
- **PER CALL**: TIME divided by CALLS.
- **%**: the share of the total time.

Gleam names change a little in Erlang:

| Gleam | Erlang |
|---|---|
| `gleam/set.contains` | `gleam@set:contains/2` |
| `day_03.solve_b` | `day_03:solve_b/1` |
| an anonymous function (`fn`, or the callback of `use`) | `day_03:'-solve_b/1-anonymous-0-'/2` |

The number after `/` is the arity: the number of arguments.

## Three types of profile

Set `type` to one of these values:

| Type | Shows | Use it to find |
|---|---|---|
| `call_count` | calls per function | loops that run more often than you expect |
| `call_time` | time per function | the slow part of the code |
| `call_memory` | words allocated per function | code that builds too many lists, tuples or maps |

`call_count` has the lowest overhead. `call_time` is the most useful one to
start with.

## Things to know

- **The profiler makes code slower.** Each call is traced, so an 11 ms solution
  can take 150 ms. Use the percentages and call counts, not the absolute times.
- **Compare before and after.** Profile, change one thing, then profile again.
  Then confirm the gain with a benchmark (`gleam dev`), because only the
  benchmark shows the real speed.
- **Work inside one function is not split.** If two versions have the same
  calls but a different speed, the cause is inside a function body. The
  profiler cannot show that.
- **Call counts are free insights.** In day 03, the counts showed that 61% of
  the checked tree pairs were thrown away. That pointed directly to the next
  optimization.

More detail: <https://www.erlang.org/doc/apps/tools/tprof.html>
