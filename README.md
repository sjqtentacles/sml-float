# sml-float

[![CI](https://github.com/sjqtentacles/sml-float/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-float/actions/workflows/ci.yml)

IEEE-754 ⟷ bytes codec in pure Standard ML: decode and encode `f16` (half),
`bf16` (bfloat16), `f32` (single) and `f64` (double) to/from a
`Word8Vector.vector`, in little- or big-endian byte order. For reading and
writing model weights and binary formats — safetensors, GGUF/npy, the CBOR /
MessagePack float types, WAVE float samples, and so on.

Decoding operates on the sign/exponent/mantissa fields with integer arithmetic
plus `Math.pow`, so it is exact and **byte-identical under MLton and Poly/ML**.
Subnormals, signed zero, ±∞ and NaN are all handled. No FFI, no `Pack*`, no
dependencies.

## Installation

```
smlpkg add github.com/sjqtentacles/sml-float
smlpkg sync
```

No dependencies; Basis library only.

## Usage

```sml
open Float

(* decode: (bytes, offset) -> real *)
val one = decodeF32Le (bytes, 0)     (* little-endian single at byte 0     *)
val x   = decodeF16Be (bytes, 6)     (* big-endian half at byte 6          *)
val w   = decodeBf16Le (bytes, 0)    (* bfloat16 (common in model weights) *)

(* encode: real -> fresh Word8Vector *)
val b = encodeF32Le 3.14159          (* 4 bytes, little-endian             *)
```

Round-trips hold: `decodeF32Le (encodeF32Le x, 0)` reproduces `x` to `f32`
precision, and `encodeF32Be 1.0` = `[0x3F, 0x80, 0x00, 0x00]`.

The format and the byte order can also be values, which suits readers that
learn the element type from a file header, and whole buffers convert in one
call:

```sml
(* apply to the (format, byte order) pair once, reuse the result *)
val get = Float.decode (Float.F32, Float.LE)
val x0  = get (bytes, 0)

(* a tensor or a block of audio samples in one call *)
val xs    = Float.decodeMany (Float.BF16, Float.LE) (Word8VectorSlice.full bytes)
val bytes = Float.encodeMany (Float.F32, Float.LE) xs

(* no exception for a truncated input *)
val r = Float.decodeOpt (Float.F64, Float.BE) (bytes, off)   (* real option *)

(* the shortest of f16/f32/f64 that holds a value exactly (CBOR) *)
val fmt = Float.shortestFormat 1.5                           (* Float.F16 *)
```

## API (`signature FLOAT`)

```sml
(* decode: (bytes, offset) -> real *)
val decodeF16Le  : Word8Vector.vector * int -> real   (* 2 bytes, little-endian *)
val decodeBf16Le : Word8Vector.vector * int -> real   (* 2 bytes *)
val decodeF32Le  : Word8Vector.vector * int -> real   (* 4 bytes *)
val decodeF64Le  : Word8Vector.vector * int -> real   (* 8 bytes *)
val decodeF16Be  : Word8Vector.vector * int -> real   (* big-endian *)
val decodeBf16Be : Word8Vector.vector * int -> real
val decodeF32Be  : Word8Vector.vector * int -> real
val decodeF64Be  : Word8Vector.vector * int -> real

(* encode: real -> fresh Word8Vector *)
val encodeF16Le  : real -> Word8Vector.vector
val encodeBf16Le : real -> Word8Vector.vector
val encodeF32Le  : real -> Word8Vector.vector
val encodeF64Le  : real -> Word8Vector.vector
val encodeF16Be  : real -> Word8Vector.vector
val encodeBf16Be : real -> Word8Vector.vector
val encodeF32Be  : real -> Word8Vector.vector
val encodeF64Be  : real -> Word8Vector.vector

(* format and byte order as values *)
datatype format = F16 | BF16 | F32 | F64
datatype endian = LE | BE
val byteSize   : format -> int                        (* 2, 2, 4, 8 *)
val formatName : format -> string                     (* "f16", "bf16", "f32", "f64" *)

(* scalar *)
val decode     : format * endian -> Word8Vector.vector * int -> real
val decodeOpt  : format * endian -> Word8Vector.vector * int -> real option
val decodeArr  : format * endian -> Word8Array.array * int -> real
val encode     : format * endian -> real -> Word8Vector.vector
val encodeInto : format * endian -> Word8Array.array * int * real -> unit

(* bulk *)
val decodeMany     : format * endian -> Word8VectorSlice.slice -> real vector
val decodeInto     : format * endian -> Word8VectorSlice.slice * real array * int -> unit
val encodeMany     : format * endian -> real vector -> Word8Vector.vector
val encodeManyInto : format * endian -> Word8Array.array * int * real vector -> unit

(* bit patterns; binary64 as (high word, low word) *)
val toBits16     : real -> Word32.word
val toBitsBf16   : real -> Word32.word
val toBits32     : real -> Word32.word
val toBits64     : real -> Word32.word * Word32.word
val fromBits16   : Word32.word -> real                (* high 16 bits ignored *)
val fromBitsBf16 : Word32.word -> real                (* high 16 bits ignored *)
val fromBits32   : Word32.word -> real
val fromBits64   : Word32.word * Word32.word -> real

(* precision *)
val roundTo        : format -> real -> real           (* nearest value of the format *)
val fits           : format -> real -> bool           (* roundTo changes nothing *)
val shortestFormat : real -> format                   (* F16, F32 or F64; never BF16 *)
val maxFinite      : format -> real
val minNormal      : format -> real
val minSubnormal   : format -> real
val nextUp         : format -> real -> real           (* least value of the format above x *)
val nextDown       : format -> real -> real           (* greatest value below x *)
val ulp            : format -> real -> real           (* gap between values around |x| *)
```

**Bounds.** The fixed-name `decode*` functions raise `Subscript` if the bytes
are not present at the offset. `decode`, `decodeArr` and `encodeInto` raise
`Subscript` for every bad offset, including one so large that `offset + size`
would overflow `int`; `decodeOpt` returns `NONE` there and raises nothing.
`decodeMany` and `decodeInto` raise `Size` unless the slice length is a
multiple of `byteSize`. `decodeInto`, `encodeInto` and `encodeManyInto` check
the whole range first, so a call that raises has written nothing.

**Rounding.** Encoding rounds the `real` (an IEEE double) to the nearest value
of the target width, ties to even. A value that rounds beyond the largest finite
one becomes ±∞; that applies to `f16`, `bf16` and `f32` alike. A value too small
for the smallest subnormal becomes a zero of the same sign.

**NaN.** Every NaN bit pattern decodes to one NaN value (the payload and the
quiet bit are not kept), and every NaN encodes to the positive quiet NaN
(`7E00`, `7FC0`, `7FC00000`, `7FF8000000000000`), whatever its sign on the host.

**Staging.** Functions that take `format * endian` do their dispatch when
applied to the pair; bind the result (`val get = decode (F32, LE)`) outside a
loop.

**Two implementations.** The fixed names use `Math.pow` and `IntInf`. The
format-as-value functions use `Real.fromManExp` and `Word32` arithmetic
instead, and return the same reals and bytes (one input excepted, see below):
the test suite compares the two on
all 65,536 patterns of each 16-bit format and on seeded 32- and 64-bit samples.
Timed on one Apple-silicon machine over one million values (MLton 20241230,
Poly/ML 5.9.2; CPU time, five runs on a busy machine): `encode` took 12 to
17 ms against 325 to 1,211 ms for the fixed names under MLton, and 40 to 85 ms
against 824 to 4,014 ms under Poly/ML. `decode` took 11 to 21 ms against 20 to
23 ms under MLton and showed no consistent gain under Poly/ML, where
`decodeMany` was usually slower than a loop over `decode`.

**One known difference between the compilers** (fixed names only):
`encodeF16*`, `encodeBf16*` and `encodeF32*` send the single double just below
half the smallest subnormal of the target (for `f32`, `2^-150 * (1 - 2^-53)`,
and its negative) to zero under MLton and to the smallest subnormal under
Poly/ML 5.9.2, whose `Real.toLargeInt IEEEReal.TO_NEAREST` returns 1 for
`0.5 - 2^-54`. `encode`, `encodeInto`, `encodeMany` and `toBits*` give zero on
both.

## Determinism

Pure `+ - * / mod div` plus `Math.pow` (which both MLton and Poly/ML defer to
the same `libm`); the bit pattern is assembled as an `IntInf` split into bytes
with `div`/`mod` (never `IntInf.~>>`, whose large-negative sign handling differs
between the compilers). Reals are compared in the test suite with an explicit
tolerance — never `Real.toString`. So `make test` and `make test-poly` produce
byte-identical output.

The format-as-value functions scale by exact powers of two from
`Real.fromManExp`, and round with an explicit floor-and-compare
(ties to even) instead of `Real.toLargeInt`. Every intermediate result is exact
in binary64, so nothing depends on `libm` or on the compiler's rounding
functions.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
round-trips pi through every width/byte-order combination, encodes/decodes
+inf, -inf, and NaN, and then uses the format-as-value, bulk, bit-pattern and
precision functions (output is byte-identical under MLton and Poly/ML):

```
Float codec demo
encodeF32Le pi          = db 0f 49 40
decodeF32Le round-trip  = 3.141593
encodeF64Le/decode      = 11 2d 44 54 fb 21 09 40 -> 3.141592653590
f16 round-trip of 1.5   = 00 3e -> 1.5000
bf16 round-trip of pi   = 49 40 -> 3.1406
big-endian f32 of pi    = 40 49 0f db -> 3.141593
+inf round-trip via f32 = +inf
-inf round-trip via f32 = -inf
NaN  round-trip via f32 = NaN

Format as a value: 0.1 at each width (big-endian)
f16  2e 66                   -> 0.099975586  exact: false
bf16 3d cd                   -> 0.100097656  exact: false
f32  3d cc cc cd             -> 0.100000001  exact: false
f64  3f b9 99 99 99 99 99 9a -> 0.100000000  exact: true

encodeMany f32 LE, 5 values = 20 bytes
decodeMany                  = 0.000000 0.250000 ~0.500000 1.000000 0.333333
decodeOpt f64 at byte 16    = NONE (only 4 bytes left)

toBits32 1.0                = 3F800000
toBits64 0.1                = 3FB99999 9999999A
fromBits16 0x3E00           = 1.5000
shortestFormat 1.5 / 100000.0 / 0.1 = f16 / f32 / f64
f16  ulp at 1.0 = 2^-10, smallest subnormal = 2^-24, nextUp 1.0 - 1.0 = 2^-10
bf16 ulp at 1.0 = 2^-7, smallest subnormal = 2^-133, nextUp 1.0 - 1.0 = 2^-7
f32  ulp at 1.0 = 2^-23, smallest subnormal = 2^-149, nextUp 1.0 - 1.0 = 2^-23
f64  ulp at 1.0 = 2^-52, smallest subnormal = 2^-1074, nextUp 1.0 - 1.0 = 2^-52
```

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
make all-tests  # both
```

269 assertions, green on MLton and Poly/ML with byte-identical output:

- textbook IEEE-754 bit patterns (`1.0 = 0x3F800000`, `π = 0x40490FDB`,
  subnormals, ±∞, NaN) plus round-trips;
- exact edge tables for each width (largest finite, smallest normal, smallest
  and largest subnormal, signed zeros, infinities), compared bit for bit through
  every entry point, and narrowing ties and thresholds;
- laws over all 65,536 patterns of `f16` and of `bf16`: `encode (decode b) = b`,
  little-endian is big-endian reversed, the format-as-value functions equal the
  fixed names, every midpoint between neighbours rounds to the even one and its
  two binary64 neighbours round to the nearer value, `nextUp`/`nextDown`/`ulp`
  step exactly one pattern;
- the same laws on 20,000 seeded `f32` patterns and 20,000 seeded `f64`
  patterns, and narrowing of 20,000 seeded doubles to each smaller width;
- bit patterns and `ulp` of every power of two from `2^-1074` to `2^1023`, in
  every format;
- bulk codecs against the scalar ones, including 120,000-value buffers, and
  every bounds error (`Subscript`, `Size`, `NONE`, no partial writes).

A law over many inputs prints one line with its failure count, so the output
stays short and identical on both compilers.

## License

MIT
