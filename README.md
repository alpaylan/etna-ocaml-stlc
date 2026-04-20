# etna-ocaml-stlc

Simply Typed Lambda Calculus property-based testing workload for
[Etna](https://github.com/alpaylan/etna-cli) (OCaml).

Depends on the shared [`etna-ocaml-util`](https://github.com/alpaylan/etna-ocaml-util)
library, vendored here as a git submodule under `./util/`. `etna workload add`
recurses submodules automatically; `steps.json` then runs
`opam install ./util --yes` before the workload build so `util` is available
in the opam switch.

## Usage

```
etna experiment create my-exp
etna workload add https://github.com/alpaylan/etna-ocaml-stlc
```
