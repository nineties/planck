# Planck benchmarks

A benchmark set that covers the features of Planck, and a record of the results across releases. The benchmarks, the measurement and the tables are Planck programs that run on the released Planck named in `.github/planck-version`.

## How a measurement runs

`bench/run.pk` runs every benchmark once in one `planck` process, from the root of a Planck checkout:

```
planck bench/run.pk SAMPLES [START]
```

* `bench/cases/NAME.pk` is a benchmark and `bench/cases/NAME.out` is its expected standard output. `run.pk` loads each case with `load(path, env_global())`, collects what it prints by replacing `write_text`, and stops with an error if the text differs from the `.out` file.
* For every case, `run.pk` takes the elapsed time (`os_time_ns`), the bytes allocated (`gc_allocated_bytes`) and the number of garbage collections (`gc_count`), and appends one `sample("NAME", ns, bytes, gcs)` line to the file `SAMPLES`.
* `START` is a value of `os_time_ns` taken just before `planck` was started. When it is given, `run.pk` also records `startup`: the time from that moment to the first line of `run.pk`, which is the time `planck` takes to read `init.pk`, `peg.pk` and `syntax.pk` and to start the program.
* The first case, `use_libs`, loads every library file with `import`. The later cases do not pay for loading a library again, so `use_libs` is the benchmark of loading libraries and the others measure the use of them. `syntax_extension` is the last case because it extends the grammar of the process.

A case is a plain Planck program that prints its result. It can be run alone with `planck bench/cases/NAME.pk`.

The measuring programs need the builtins `os_time_ns`, `gc_allocated_bytes`, `gc_count`, `os_run` and `os_list_dir`.

## Start-up is a benchmark of its own

`planck` reads `planck/init.pk`, `planck/peg.pk` and `planck/syntax.pk` before it runs a program (see the `startup` row of `results.md`). A process runs all the cases, so this cost is paid once per process instead of once per benchmark. `startup` is recorded for every release in rows of its own.

## Build time

When `measure.pk` is given `build=true`, it also measures the time to build the VM, in the row `build_by_planck` after the cases. The released Planck first builds the VM of the measured version, once and without a row. `build_by_planck` is the time that VM takes to build the same VM again.

Both builds run `planck/tests/support/vm_build.pk OUTPUT`, which writes the executable of the VM to `OUTPUT` and stops. The tests of `planck/tests/vm_main.pk` are not run. Each round runs the second build once, and the row is the median of the rounds, like the cases. The time is taken outside the process, so the bytes allocated and the garbage collections of the row are 0. One build takes from about 30 minutes to more than an hour, so the row is measured only when it is asked for.

The row `build_by_planck0` in the record is the time `planck0` took to build the VM of that version. It is no longer measured.

## Partial evaluation

`bench/pe/run.pk` compares a program run by the VM with the same program after partial evaluation by `pe::specialize`, whose residual runs in native. It runs from the root of a Planck checkout:

```
planck bench/pe/run.pk SAMPLES [ROUNDS]
```

* `bench/pe/NAME.pk` is a case. It sets `pe_case` to `PeCase{name, section, entry, statics, args, reps}`: a `pe{| |}` section, the name of its entry function, the list of pairs `(parameter, value)` of the static parameters, the values of the other parameters and the number of calls. `power.pk` is `power(x, n)` with `n` fixed, and `interp.pk` is a small interpreter with its program fixed, the form of the first Futamura projection.
* `run.pk` specializes every case once, gives the residuals to `pe::emit::program`, and links them with the VM into the executable `tmp-pe-bench.bin`, once for the whole run. The VM of this executable defines only the integer builtins and `call_residual`, and does not read `planck/init.pk`.
* For each of the `ROUNDS` rounds (1 when it is not given) and each case, `run.pk` runs `pe::specialize` again and stops if it gives another residual, then starts the executable with the section, a call of the entry with the static values (before) and a call of the residual through `call_residual` (after). The executable defines the functions of the section in the VM, makes the `reps` calls of before, then those of after, adds up the values of each, and stops with an error when the two sums differ.
* Every round appends three lines to `SAMPLES` per case, in the form of `run.pk`: `NAME_before` and `NAME_after` are the time, the bytes allocated and the garbage collections of the calls in the VM of the executable, and `NAME_pe_time` is those of `pe::specialize` in the process of `run.pk`.
* `record.pk` takes the median of each row of `SAMPLES` over the rounds, as for the other benchmarks.

Building the executable assembles the whole VM, so one run takes much longer than the calls it measures.

## Coverage

| benchmark | feature | existing test or example with the same feature |
|---|---|---|
| `startup` | loading `init.pk`, `peg.pk`, `syntax.pk` | none |
| `use_libs` | `import` of every library file | `tests/import.pk`, `tests/lib.pk` |
| `recursion` | partial functions (`fun`, `\|` alternatives), deep recursion | `examples/fib.pk` |
| `match` | `match`, constructor, tuple and typed patterns, guards | `examples/destructure.pk`, `examples/pattern_or.pk` |
| `partial_fusion` | closures composed from partial functions | `tests/define.pk` |
| `list_lib` | `lib/list.pk`: map, filter, sort, zip, append | `tests/lib.pk`, `examples/list.pk` |
| `vector_table` | `lib/vector.pk`, `lib/table.pk` | `tests/lib.pk` |
| `strings` | `lib/string.pk`: buffer, split, join, search | `tests/lib.pk` |
| `bigint` | arbitrary-precision integers | `tests/bigint.pk` |
| `bytes_bitset` | `lib/bytes.pk`, `lib/bitset.pk` | only referenced from `tests/module.pk`, `tests/import.pk` |
| `effects_nondet` | `perform` and `handle` with a resumed continuation, n queens | `examples/queens.pk`, `examples/nondet.pk` |
| `effects_state` | state passing through handlers | `examples/state.pk` |
| `exceptions` | handlers that resume many times | `examples/exception.pk` |
| `macro` | `macro`, quasi-quotation, `eval` of a quoted expression | `tests/macro.pk`, `examples/macro.pk` |
| `syntax_extension` | `::=` grammar rules, `parser_parse`, extending the syntax | `examples/extend.pk`, `examples/calc.pk` |
| `gc_alloc` | allocation of lists, tuples and arrays (garbage collector) | none |
| `pretty_error` | `lib/pretty.pk`, `lib/error.pk` | `tests/lib.pk` |
| `modules_records` | `module`, `export` | `tests/module.pk` |
| `loops_closures` | `while`, `for`, closures with mutable state | `tests/core.pk` |
| `getopt` | `lib/getopt.pk` | `tests/lib.pk`, `examples/greet.pk` |

## Files

* `measure.pk KEY=VALUE...` runs `run.pk` on the checkout of the measured version for the given number of rounds, then runs `record.pk` and `report.pk`. The keys are `planck_bin`, `cur`, `out`, `ref`, `commit`, `planck` (the version of `planck_bin`), `rounds`, `build`, `summary` and, to record the result, `results` and `results_md`.
* `run.pk SAMPLES [START]` measures every case once and appends the samples to `SAMPLES`.
* `record.pk OUT CUR_SAMPLES META` takes the median of the samples of each case and appends one `machine(...)` line and one `result(...)` line per case to `OUT`. `META` is a file of `key=value` lines: `ref`, `commit`, `planck`, `nproc`, `os`, `cpu`, `date`, `rounds`.
* `report.pk RESULTS OUT` writes the tables in Markdown from a file of `result(...)` lines.
* `results.pk` is the record, one line per benchmark and release. `results.md` is the tables made from it.

Fields of a `result` line: case, ref (tag or branch), commit, runner, date, rounds, time in ns (median), bytes allocated, garbage collections. The runner is what ran the benchmarks. The lines up to the commit `42b528a` were run by `planck0` and have only its version, such as `v0.1.19`. Later lines have `Planck` and the version, such as `Planck v0.5.0`. The column `run by` of `results.md` shows `planck0 v0.1.19` or `Planck v0.5.0`. The machine is not repeated in them. `results.pk` starts with one `machine(os, cpu with the memory size, nproc)` line, which is written by the first recorded run.

Memory is recorded as the bytes allocated and the garbage collections of each case. These two values do not depend on the speed of the machine. The tables show the bytes allocated only.

## Recording

The workflow `.github/workflows/bench.yml` runs on GitHub Actions. The job runs on the dedicated VM `benchmark` (runner label `planck-bench`), which is started for the run and stopped after it. Every version is measured on this one machine, so the record keeps the OS, the CPU name and the number of cores once, in the `machine` line, and the commit of the measured version next to every column.

* The workflow starts only by a manual run (`workflow_dispatch`). It takes the version to measure (`ref`: branch, tag or commit, whose `bench/measure.pk` takes `planck_bin`), the number of runs (`rounds`, default 5) and whether to measure the build time (`build`, default off). It always opens a pull request that adds the lines to `results.pk` and regenerates `results.md`. Merging the pull request is a human decision. The tables also appear in the summary of the run.
* The repository setting "Allow GitHub Actions to create and approve pull requests" has to be on for the pull request.
