# sml-prng

[![CI](https://github.com/sjqtentacles/sml-prng/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-prng/actions/workflows/ci.yml)

Seedable, deterministic, **byte-identical** pseudo-random number generators in
pure Standard ML — no FFI, no external dependencies, identical streams under
both [MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

Six generators, all behind one `RANDOM` signature:

- **SplitMix64** — fast, single-word state; also used to seed the xoshiro
  family.
- **xoshiro256\*\*** (`Xoshiro256ss`) — Blackman & Vigna, four-word state,
  excellent quality; the all-purpose choice.
- **xoshiro256++** (`Xoshiro256pp`) and **xoshiro256+** (`Xoshiro256p`) — the
  same state and transition with other output functions; `+` is the fastest
  and is meant for reals.
- **xoroshiro128++** (`Xoroshiro128pp`) — two-word state.
- **pcg32** (`Pcg32`) — O'Neill's PCG XSH-RR 64/32, with selectable streams and
  O(log n) skip-ahead.

SplitMix64, xoshiro256\*\* and pcg32 reproduce their **published reference
output vectors exactly**; xoshiro256++, xoshiro256+ and xoroshiro128++ are
checked from the explicit states (1,2,3,4) and (1,2), the vectors also used by
the reference tests of the Rust `rand_xoshiro` crate, so a seed pins the same
stream
everywhere — across runs, machines, and both compilers. All arithmetic is on
masked `Word64.word`, which is why MLton and Poly/ML (with its 63-bit native
int) agree bit-for-bit.

**None of these generators is cryptographically secure.** A few outputs are
enough to reconstruct the state; do not use them for keys, tokens, or anything
an adversary must not predict.

## Status

- 656 assertions (including golden-vector tests), green on MLton and Poly/ML.
- Basis-library only; deterministic across compilers.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-prng
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-prng/prng.mlb
in
  ...
end
```

This brings into scope:

- the generators `SplitMix64`, `Xoshiro256ss`, `Xoshiro256pp`, `Xoshiro256p`,
  `Xoroshiro128pp`, `Pcg32`, and `Prng`, a structure holding all six;
- the signatures `RANDOM`, `RANDOM_EXT`, `RANDOM_GEN`, `XOSHIRO256`, `PCG32`;
- for writing your own generator, `signature RANDOM_CORE` and
  `functor RandomCore` (see [Adding a generator](#adding-a-generator));
- implementation names you should not rely on: `PrngHelpers`, `PrngDraw`,
  `PRNG_HELPERS_CORE`, `PRNG_DRAW_CORE`, and `W` (an abbreviation of `Word64`
  that the MLB has always exported; define your own rather than using it).

## Quick start

```sml
(* Generators are pure: thread the returned state. *)
val s0 = Xoshiro256ss.seed 0w12345
val (w1, s1) = Xoshiro256ss.next s0      (* a Word64 *)
val (r,  s2) = Xoshiro256ss.real01 s1    (* a real in [0,1) *)
val (n,  s3) = Xoshiro256ss.intRange (1, 6) s2   (* a dice roll, unbiased *)
val (b,  s4) = Xoshiro256ss.bool s3

(* Shuffle a list reproducibly. *)
val (deck, _) = Pcg32.shuffle (List.tabulate (52, fn i => i)) (Pcg32.seed 0w7)
```

Because everything is pure, the same seed always yields the same stream:

```sml
val (a, _) = SplitMix64.words 5 (SplitMix64.seed 0w0)
val (b, _) = SplitMix64.words 5 (SplitMix64.seed 0w0)
(* a = b *)
```

## The `RANDOM` signature

| Function | Meaning |
| --- | --- |
| `seed : Word64.word -> state` | seed a generator |
| `next : state -> word * state` | core step: output word + next state |
| `real01 : state -> real * state` | a real in `[0, 1)`: 53 uniform bits over 2^53 (the top 53 bits of one 64-bit output; of two joined outputs on pcg32) |
| `bool : state -> bool * state` | a boolean: the top bit of one output (bit 63; bit 31 on pcg32) |
| `intRange : int * int -> state -> int * state` | unbiased int in `[lo, hi]`; `Domain` if `lo > hi` |
| `words : int -> state -> word list * state` | first `n` outputs; `Domain` if `n < 0` |
| `shuffle : 'a list -> state -> 'a list * state` | Fisher–Yates permutation |

`RANDOM` itself is unchanged from earlier releases, so code written against it
(including your own structures that match it) keeps compiling. Every generator
here also has the following.

## `RANDOM_EXT`: more uniform draws and selection

`RANDOM_EXT` is `RANDOM` plus:

| Function | Meaning |
| --- | --- |
| `word32 : state -> Word32.word * state` | 32 uniform bits (high half of a 64-bit output; the raw output on pcg32) |
| `wordBelow : Word64.word -> state -> Word64.word * state` | unbiased word in `[0, n)`; `Domain` if `n = 0w0` |
| `bytes : int -> state -> Word8Vector.vector * state` | `n` uniform bytes: the outputs written little-endian in the order drawn (see below for how many are consumed); `Domain` if `n < 0` |
| `realRange : real * real -> state -> real * state` | a real in `[lo, hi]` as `lo + (hi - lo) * real01` (`hi` only through rounding; if `hi - lo` overflows, `lo * (1 - u) + hi * u`); `Domain` unless `lo <= hi` and both are finite |
| `real01Open : state -> real * state` | a real in the open interval `(0, 1)`, safe for `Math.ln` |
| `choose : 'a vector -> state -> 'a * state` | a uniformly chosen element; `Empty` on a zero-length vector |
| `sample : int -> 'a vector -> state -> 'a vector * state` | `k` elements at distinct positions, without replacement; `Domain` if `k < 0` or `k > length` |
| `permutation : int -> state -> int vector * state` | a uniform permutation of `0 .. n-1`; `Domain` if `n < 0` |
| `shuffleVector : 'a vector -> state -> 'a vector * state` | `shuffle` for vectors: same draws, same order |

```sml
val s0 = Xoshiro256pp.seed 0w1
val (buf, s1)  = Xoshiro256pp.bytes 16 s0                 (* 16 bytes *)
val (x, s2)    = Xoshiro256pp.realRange (~1.0, 1.0) s1
val (u, s3)    = Xoshiro256pp.real01Open s2               (* never 0.0 *)
val e          = ~ (Math.ln u)                            (* exponential variate *)
val (card, s4) = Xoshiro256pp.choose (Vector.fromList ["A", "K", "Q"]) s3
val (hand, s5) = Xoshiro256pp.sample 5 (Vector.tabulate (52, fn i => i)) s4
val (perm, _)  = Xoshiro256pp.permutation 10 s5
```

## `RANDOM_GEN`: saving and restoring state

`RANDOM_GEN` is `RANDOM_EXT` plus:

| Function | Meaning |
| --- | --- |
| `toWords : state -> Word64.word list` | the state as words: 1 (SplitMix64), 4 (xoshiro256), 2 (xoroshiro128: `[s0, s1]`; pcg32: `[state, increment]`) |
| `fromWords : Word64.word list -> state option` | the inverse; `NONE` for a wrong length, an all-zero xoshiro/xoroshiro state, or an even pcg32 increment |

```sml
val saved = Xoshiro256ss.toWords s               (* checkpoint *)
val s' = valOf (Xoshiro256ss.fromWords saved) (* continues exactly as s *)
```

`fromWords` uses the words as given (no mixing), which is also how to start
from an explicit reference state; for ordinary seeding use `seed`.

## `XOSHIRO256`: jumps

`Xoshiro256ss`, `Xoshiro256pp` and `Xoshiro256p` match `XOSHIRO256`, which is
`RANDOM_GEN` plus:

| Function | Meaning |
| --- | --- |
| `jump : state -> state` | the state 2^128 steps ahead |
| `longJump : state -> state` | the state 2^192 steps ahead |

Repeated `jump`s give 2^128 non-overlapping substreams of 2^128 outputs each,
e.g. one per worker; `longJump` gives 2^64 starting points, each with room for
2^64 `jump`s.

```sml
val lane0 = Xoshiro256ss.seed 0w2024
val lane1 = Xoshiro256ss.jump lane0
val lane2 = Xoshiro256ss.jump lane1
```

## `PCG32`: streams and skip-ahead

`Pcg32` matches `PCG32`, which is `RANDOM_GEN` plus:

| Function | Meaning |
| --- | --- |
| `seedStream : {seed : Word64.word, stream : Word64.word} -> state` | seed on a chosen stream (`pcg32_srandom_r`); `seed w` is stream 54. The top bit of `stream` is ignored |
| `advance : Word64.word -> state -> state` | the state `n` outputs ahead, in O(log n); `advance (0w0 - k)` steps back `k` |

```sml
val a = Pcg32.seedStream {seed = 0w42, stream = 0w1}
val b = Pcg32.seedStream {seed = 0w42, stream = 0w2}   (* a different sequence *)
val later = Pcg32.advance 0w1000000 a                  (* skip a million outputs *)
```

## Adding a generator

Write a structure with a state type, a `seed`, and a `next` whose output is
uniform over all 64 bits (that is `signature RANDOM_CORE`), and apply
`RandomCore`. The result matches `RANDOM_EXT`, so it has every helper above:

```sml
structure Lcg =
  RandomCore (
    struct
      type state = Word64.word
      fun seed w = w
      fun next s =
        let val s' = s * 0wx5851F42D4C957F2D + 0w1
        in (Word64.xorb (s', Word64.>> (s', 0w32)), s') end
    end)

val (roll, _) = Lcg.intRange (1, 6) (Lcg.seed 0w1)
```

### Conventions

- Generators are **pure functions**; there is no hidden mutable state. Thread
  the returned `state` to advance the stream.
- `intRange` uses rejection sampling, so the distribution is unbiased; it
  raises `Domain` if `lo > hi` and handles `lo = hi` without dividing by zero.
  `wordBelow`, `choose`, `sample`, `permutation` and both shuffles are built on
  the same rule. A draw with only one possible result (`intRange (x, x)`,
  `wordBelow 0w1`, `choose` of one element) consumes nothing.
- `words` raises `Domain` for `n < 0`.
- `bytes n` consumes exactly: `ceil (n / 8)` outputs on the 64-bit generators
  (eight bytes per output); `ceil (n / 4)` outputs on pcg32 (four bytes per
  output, so the bytes are the `pcg32_random_r` results written little-endian
  one after another); `2 * ceil (n / 8)` outputs on xoshiro256+ (eight bytes
  per two outputs). A final partial group keeps its low bytes and drops the
  rest of that one draw, so `bytes (a + b)` is `bytes a` then `bytes b` only
  when `a` is a multiple of the group size.
- `SplitMix64.seed` is the identity: the seed is the state. Seeds `s` and
  `s + 0x9E3779B97F4A7C15` therefore give the same stream shifted by one
  output; if you need unrelated streams from related seeds, use a xoshiro
  generator (whose `seed` mixes) with `jump`, or pcg32 streams.
- The xoshiro256 generators and xoroshiro128++ are seeded through SplitMix64
  (four and two outputs), so even an all-zero seed yields a healthy,
  non-degenerate stream. pcg32 is seeded by its own reference procedure,
  `pcg32_srandom_r`, not through SplitMix64.
- xoshiro256+ has weak low output bits, so its helpers read only the high bits
  of each output: `real01` and `bool` as usual, `word32` the top 32, and
  `intRange`/`wordBelow` the top 53. Where it needs more than 53 bits
  (`intRange`/`wordBelow` spans over 2^53, and `bytes`) it takes two outputs:
  the top 53 bits of the first above the top 11 of the second. `next` and
  `words` return the raw outputs.
- pcg32's `next` and `words` yield raw 32-bit outputs, and `bool`, `shuffle` and
  `intRange` use one output per draw. `real01`, and `intRange` over more than
  2^32 values, join two consecutive outputs (the first is the high half).
- pcg32 uses the canonical reference stream selector (`seq = 54`), matching the
  official C demo's output for a given seed.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Example

[`examples/demo.sml`](examples/demo.sml) seeds each generator with a fixed
constant and prints the first words in hex, followed by ten unbiased dice rolls
a Fisher–Yates shuffle, and a tour of the newer operations (jumps,
streams and skip-ahead, state restore, bytes, sampling). Because the generators are pure and masked to
`Word64`, the output is identical on every run and on both compilers (the hex
words match each generator's published reference vectors). Run it with:

```
$ make example
SplitMix64 (seed 0):   E220A8397B1DCDAF 6E789E6AA1B965F4 06C45D188009454F F88BB8A8724C81EC 1B39896A51A8749B
Xoshiro256** (seed 0): 99EC5F36CB75F2B4 BF6E1F784956452A 1A5F849D4933E6E0 6AA594F1262D2D2C BBA5AD4A1F842E59
Pcg32 (seed 42):       A15C02B7 7B47F409 BA1D3330 83D2F293 BFA4784B CBED606E
10 dice rolls (seed 12345): 3 4 4 1 4 5 3 3 2 2
shuffle 1..10 (seed 777):   8 6 4 2 1 7 3 9 10 5
Xoshiro256++ (seed 0): 53175D61490B23DF 61DA6F3DC380D507 5C0FDF91EC9A7BFC
3 jump substreams, first word: 99EC5F36CB75F2B4 376215EDC846D62C A72791F60C825A41
Pcg32 stream 1, after skipping 1000000: FAF3D44A
Pcg32 state restored from words: true
8 bytes (seed 2024):        D5 EC 8E F8 EC 8F 6D 9F
5 of 52 without replacement: 39 32 28 15 48
choose: scissors
```

## License

MIT — see [LICENSE](LICENSE).
