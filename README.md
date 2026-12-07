# Monda

A hobby experiment: MuVM, a verified analogue of LLVM.
The machine, language and semantics of MuVM are defined in Lean, and programs are proved in Lean.
The Monda language on top of MuVM is deferred.

Early stage, nothing is fixed.

## Build

```
nix-shell
lake build
```

Lean version is pinned in `lean-toolchain`.

## Layout

- `Monda/`: the library: machine, AST and semantics of MuVM
- `Examples/`: examples, written by hand

## Docs

- [DESIGN.md](DESIGN.md): design decisions
- [ROADMAP.md](ROADMAP.md): state, next steps, deferred
