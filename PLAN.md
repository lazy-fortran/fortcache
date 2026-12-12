# fortcache plan

fortcache caches Fortran compilations the way ccache caches C and C++ ones.
ccache refuses Fortran sources ("unsupported source language"), so CMake and
fpm users rebuild every Fortran object from scratch after a clean, a branch
switch or a fresh checkout. fortcache wraps one compiler invocation, returns
the stored object and module files when every input is unchanged, and
otherwise compiles and stores the result.

## Use

```sh
fortcache gfortran -c src/a.f90 -J build/mod -o build/a.o   # explicit
ln -s "$(command -v fortcache)" ~/bin/fortcache-bin/gfortran # masquerade
cmake -DCMAKE_Fortran_COMPILER_LAUNCHER=fortcache ...
fpm build --compiler ~/bin/fortcache-bin/gfortran            # or fpm-cache
fortcache --stats | --clear | --evict
```

Invoked under a compiler's name, fortcache runs the first compiler of that
name on `PATH` after its own directory. fpm derives its flags from the compiler
name, so masquerading keeps fpm's behaviour.

## Contract

Only compilations of exactly one Fortran source with `-c`, a known compiler
family and a known option set are cached. Everything else (linking, several
sources, unknown options, `-` as input) runs the compiler unchanged. A cache
fault never fails a build: fortcache then compiles directly.

The action key is the SHA-256 of

1. the compiler identity: resolved path, size and modification time, and the
   output of `-dumpversion`, memoised per identity;
2. the arguments with output paths (`-o`, the module directory) replaced by
   roles, and the working directory when debug information is requested;
3. the source text: the preprocessed text (`-E`) when the source is
   preprocessed (upper-case suffix, `-cpp`, `-fpp`), else the bytes of the
   source and of every `include` file, resolved like the compiler does;
4. for every module the source uses, the bytes of the module file the
   compiler would read: `<name>.mod` in the module directory, then the `-I`
   directories in order. Submodules add the ancestor `.smod`. A module file
   that is not found counts as compiler-provided (intrinsic, `omp_lib`) and is
   covered by the compiler identity.

The result holds the object, the `.mod` and `.smod` files of the modules the
source defines, the compiler's standard output and error, and is stored only
for exit status 0. A hit replays the output, writes the object and writes a
module file only when its bytes differ, so an unchanged interface keeps its
modification time and does not trigger the build system's recompilation
cascade.

Storage is the [fx](https://github.com/lazy-fortran/fx) content-addressed
action store, the store fo uses, with its RAM tier: results stay in tmpfs
until reused, then reach the disk in batches. Defaults: `~/.cache/fortcache`
(`FORTCACHE_DIR`), 10 GiB cap (`FORTCACHE_MAX_SIZE`), entries unused for 30
days evicted (`FORTCACHE_MAX_AGE`). `FORTCACHE_DISABLE=1` bypasses the cache.
Pointing `FORTCACHE_DIR` at fo's store shares one cache.

## Stages

1. gfortran on Linux and macOS: argument model, key, store, masquerade,
   statistics. Acceptance tests below.
2. CMake launcher and fpm (through
   [fpm-cache](https://github.com/lazy-fortran/fpm-cache)) on real projects:
   stdlib, json-fortran, the fpm-dev `bigmod` benchmark.
3. flang, ifx and nvfortran argument models.
4. Remote tier through the fo remote-cache protocol (fo PR #369).

## Acceptance tests

Each test drives the real compiler through the fortcache executable.

- An identical rebuild in a fresh build directory is a hit, and the restored
  object links into a program that runs.
- A changed source, include file, preprocessor define or flag is a miss.
- A changed `.mod` of a used module is a miss. A body-only change of that
  module leaves its `.mod` unchanged, so the user is a hit.
- A hit leaves an identical existing `.mod` untouched (same modification time).
- Warnings are replayed on a hit. Failed compilations are not stored.
- Linking and unknown options pass through.

## Benchmarks

The [fpm-dev benchmark](https://github.com/krystophny/fpm-dev/tree/main/bench)
gains rows for fpm and CMake/Ninja with fortcache, cold and warm cache, next
to fo.

## Non-goals

No build system, dependency scheduler or distributed compilation. fo stays the
tool for dependency-aware incremental builds and test selection.
