# fortcache

Compiler cache for Fortran. ccache does not cache Fortran sources, so CMake and
fpm builds recompile every object after a clean, a branch switch or a fresh
checkout. fortcache wraps a gfortran compilation, keys it by the compiler, the
arguments, the (preprocessed) source, its `include` files and the module files
it uses, and restores the stored object and module files when nothing changed.

```sh
fpm install                                  # needs gfortran and fpm
fortcache gfortran -c a.f90 -J mod -o a.o    # wrap one compilation
cmake -DCMAKE_Fortran_COMPILER_LAUNCHER=fortcache ..
ln -s "$(command -v fortcache)" ~/.local/fortcache-bin/gfortran
fpm build --compiler ~/.local/fortcache-bin/gfortran
fortcache --stats | --clear | --evict
```

For fpm, [fpm-cache](https://github.com/lazy-fortran/fpm-cache) sets this up
as `fpm cache build`.

A restored module file is written only when its bytes differ, so an unchanged
interface does not trigger the build system's recompilation of the module's
users. A second checkout of a project reuses the results of the first when its
build passes relative paths, as fpm does. Compilations that write other side outputs (coverage, dumps, dependency
files), compile several sources or link run the compiler unchanged.

| Variable | Default | Meaning |
|---|---|---|
| `FORTCACHE_DIR` | `~/.cache/fortcache` | cache location |
| `FORTCACHE_MAX_SIZE` | `10G` | size cap (`K`, `M`, `G`, `T`) |
| `FORTCACHE_MAX_AGE` | `2592000` | seconds an unused entry is kept |
| `FORTCACHE_DISABLE` | unset | `1` bypasses the cache |
| `FORTCACHE_COMPILER` | unset | compiler a link of the same name stands for |
| `FORTCACHE_SYNC` | unset | `1` syncs every entry to disk (fortsched durable store) |

Results live in RAM first (a per-user tmpfs store shared with fo) and reach
the disk when a later compilation reuses them. Eviction drops one-off results
before reused ones. The design and its sources are in fortsched's
[cache architecture](https://github.com/lazy-fortran/fortsched/blob/main/doc/CACHE_ARCHITECTURE.md).

The store is the content-addressed action store of
[fortsched](https://github.com/lazy-fortran/fortsched), also used by
[fo](https://github.com/lazy-fortran/fo). Design and stages: [PLAN.md](PLAN.md).

## Test

```sh
fpm install --prefix /tmp/fc && FORTCACHE_EXE=/tmp/fc/bin/fortcache fpm test
```

MIT licensed.
