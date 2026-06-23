# sml-mancala

[![CI](https://github.com/sjqtentacles/sml-mancala/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-mancala/actions/workflows/ci.yml)

Pure Standard ML **Kalah (Mancala)**: sowing, captures, extra turns when last stone lands in store, terminal sweep, and adversarial search via the vendored `sml-gametree` engine.

## Running `make example` prints:

```
=== Kalah Mancala (4 stones/pit) ===
N-store: 0
  N: 4 4 4 4 4 4
  S: 4 4 4 4 4 4
S-store: 0
Legal moves: 0,1,2,3,4,5

After S plays pit 2 (lands in store -> extra turn):
N-store: 0
  N: 4 4 4 4 4 4
  S: 4 4 0 5 5 5
S-store: 1
To move: South

Best move for South (depth 4): pit 2
```

## API

```sml
val startPos  : int -> state        (* n stones per pit *)
val legalMoves  : state -> int list
val makeMove    : state -> int -> state
val terminal    : state -> bool
val finalScore  : state -> int * int  (* (South, North) stores after sweep *)
val winner      : state -> int option
val bestMove    : int -> state -> int option
val toString    : state -> string
val South : int   val North : int   val PITS : int
```

## Build & test

```sh
make test && make test-poly && make example
```

## Tests

**16 deterministic checks**: start position, sowing pit-2 (extra turn), total stone conservation after full game (=48), bestMove, toString.

## License

MIT. See [LICENSE](LICENSE).
