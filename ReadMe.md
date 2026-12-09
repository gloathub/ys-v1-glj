# ys-v1-glj

`ys-v1-glj` is the precompiled Glojure runtime for YAMLScript v1. It combines
the portable `org.yamlscript/ys.v1` sources with Go-native implementations of
the runtime backends that are unavailable on Glojure, then commits the
generated Go loaders as a normal Go module.

The YAMLScript standard library lives in the shared `yamlscript.*` namespaces
with a thin `ys.vN.*` layer per major version over them (see
`yamlscript.layer` in YAMLScript). A module ships `yamlscript.*` plus the
layers and `ys.vN` umbrella of every major version up to its API version:
`ys-v1-glj` (API 1) ships `ys.v0.*` and `ys.v1.*`; its sibling `ys-v0-glj`
(API 0) ships only `ys.v0.*`. Generated programs link exactly one of them.

The generated `source/` tree is shipped too, allowing downstream Glojure AOT
compilers to analyze programs against the exact runtime used by the loaders.
The generated `bb/runtime.clj` bundles the unmodified portable upstream
sources for self-contained Babashka programs.

Go programs load the runtime before requiring generated application code:

```go
import ysglj "github.com/gloathub/ys-v1-glj/runtime"

func main() {
    ysglj.Load()
    // Require and invoke the generated application namespace.
}
```

`runtime.APIVersion` and `runtime.Majors` tell a program which `ys.vN`
umbrellas the runtime provides.

## Development

```bash
make generate
make test
make check-generated
```

Change the upstream YAMLScript sources or the adaptations in `src/` and
`patches/`, then regenerate instead of editing generated files.
With `YS_SOURCE` unset, generation downloads the Clojars JAR pinned by
`YS-1-VERSION` in the makes `ys-1.mk`.
To generate and test against an unpublished YAMLScript source tree:

```bash
make test YS_SOURCE=/path/to/yamlscript/core/lib
```

`YS-API` in `Makefile` is the API version of this module and must match the
module name in `go.mod`; `script/generate` checks that.

Gloat automatically uses this development checkout when it is located at
`repos/ys-v1-glj` inside the Gloat repository.
YAMLScript's native build separately fetches its pinned runtime revision
and regenerates it from its own sources.

The patch in `patches/` is temporary until its AOT-safety changes are
released by YAMLScript.

The temporary YAMLScript changes are:

- Wrap host vars in forwarding functions instead of interning their values,
  so Glojure can AOT-link them.
- Route Glojure environment, working-directory, executable, argument, host,
  OS, architecture, and PID access through the native `yamlscript.platform`
  namespace.
- Route standard `read` and `write` through the native filesystem backend,
  preserving the `YS_MODULES` access checks.
- Skip host runtime-variable binding while `*compile-files*` is true; exports
  and aliases are still installed for application analysis, and normal
  binding runs when the generated loader executes.

## Release

Release from a clean `main` branch that contains the current `origin/main`:

```bash
make release VERSION=x.y.z
```

The target updates the module `VERSION` in `Makefile`, regenerates and tests
the runtime, verifies the committed generated files, commits the version
change, creates the annotated root tag `vx.y.z`, and atomically pushes `main`
and the tag. `YS-1-VERSION` is the YAMLScript runtime source version
pinned by makes and is not changed by a module release.

When makes updates `YS-1-VERSION`, generate and test from the published JAR and
commit the generated files before running `make release`.
Keep `ReadMe.md` as the sole readme file to avoid filename collisions in Go
module archives.

If publication fails after the release commit and tag were created, retry
from a branch containing that commit:

```bash
make release-resume v=x.y.z a=1
```

This publishes the existing tagged release commit and annotated tag without
rebuilding or changing the version.
The tagged commit must be in the current branch history and its version
must match.
Later commits and working tree changes remain local, so release helper
fixes can be committed without changing the release being published.
