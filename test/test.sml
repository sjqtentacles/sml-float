(* Tests for sml-float: golden IEEE-754 bit patterns as the oracle.

   Reals are compared with an explicit tolerance (never Real.toString, which
   differs across compilers); exact bit-pattern decodes use a tiny absolute
   tolerance, round-trips a relative one. Special values (inf/NaN/-0.0) are
   checked with predicates. Encoded bytes are compared exactly as int lists. *)

structure Tests =
struct
  open Harness
  structure F = Float

  fun nearAbs eps (a, b) = Real.abs (a - b) <= eps
  fun nearRel eps (a, b) =
      let val d = Real.abs (a - b)
          val m = Real.max (Real.abs a, Real.abs b)
      in d <= eps orelse d <= eps * m end
  val tiny = 1E~30

  fun vec (bs : int list) = Word8Vector.fromList (List.map Word8.fromInt bs)
  fun bytesOf v = List.tabulate (Word8Vector.length v, fn i => Word8.toInt (Word8Vector.sub (v, i)))

  fun run () =
    let
      (* ---- f32 decode: big-endian bit patterns ---- *)
      val () = section "f32 decode (big-endian)"
      val () = check "1.0 = 0x3F800000"  (nearAbs tiny (F.decodeF32Be (vec [0x3F,0x80,0x00,0x00], 0), 1.0))
      val () = check "2.0 = 0x40000000"  (nearAbs tiny (F.decodeF32Be (vec [0x40,0x00,0x00,0x00], 0), 2.0))
      val () = check "0.5 = 0x3F000000"  (nearAbs tiny (F.decodeF32Be (vec [0x3F,0x00,0x00,0x00], 0), 0.5))
      val () = check "-1.0 = 0xBF800000" (nearAbs tiny (F.decodeF32Be (vec [0xBF,0x80,0x00,0x00], 0), ~1.0))
      val () = check "pi = 0x40490FDB"   (nearRel 1E~6 (F.decodeF32Be (vec [0x40,0x49,0x0F,0xDB], 0), Math.pi))
      val () = check "0.0 = 0x00000000"  (nearAbs tiny (F.decodeF32Be (vec [0,0,0,0], 0), 0.0))
      val () = check "min subnormal 2^-149"
                     (nearRel 1E~6 (F.decodeF32Be (vec [0,0,0,1], 0), Math.pow (2.0, ~149.0)))
      val () = check "+inf = 0x7F800000"
                     (let val x = F.decodeF32Be (vec [0x7F,0x80,0,0], 0)
                      in not (Real.isFinite x) andalso x > 0.0 end)
      val () = check "-inf = 0xFF800000"
                     (let val x = F.decodeF32Be (vec [0xFF,0x80,0,0], 0)
                      in not (Real.isFinite x) andalso x < 0.0 end)
      val () = check "NaN = 0x7FC00000"  (Real.isNan (F.decodeF32Be (vec [0x7F,0xC0,0,0], 0)))
      val () = check "-0.0 = 0x80000000" (Real.signBit (F.decodeF32Be (vec [0x80,0,0,0], 0)))

      (* ---- f32 decode: little-endian + offset ---- *)
      val () = section "f32 decode (little-endian)"
      val () = check "LE 1.0" (nearAbs tiny (F.decodeF32Le (vec [0x00,0x00,0x80,0x3F], 0), 1.0))
      val () = check "LE pi"  (nearRel 1E~6 (F.decodeF32Le (vec [0xDB,0x0F,0x49,0x40], 0), Math.pi))
      val () = check "LE at byte offset 2"
                     (nearAbs tiny (F.decodeF32Le (vec [0xFF,0xFF, 0x00,0x00,0x80,0x3F], 2), 1.0))

      (* ---- f64 decode ---- *)
      val () = section "f64 decode"
      val () = check "1.0 = 0x3FF0..."  (nearAbs tiny (F.decodeF64Be (vec [0x3F,0xF0,0,0,0,0,0,0], 0), 1.0))
      val () = check "pi = 0x400921FB54442D18"
                     (nearAbs 1E~15 (F.decodeF64Be (vec [0x40,0x09,0x21,0xFB,0x54,0x44,0x2D,0x18], 0), Math.pi))
      val () = check "-2.0"             (nearAbs tiny (F.decodeF64Be (vec [0xC0,0,0,0,0,0,0,0], 0), ~2.0))
      val () = check "LE 1.0"           (nearAbs tiny (F.decodeF64Le (vec [0,0,0,0,0,0,0xF0,0x3F], 0), 1.0))

      (* Exact patterns whose low mantissa word has bit 31 set (it does not fit
         a 32-bit int), plus the last value below that. *)
      fun f64Is (bs, x) =
          (Real.== (F.decodeF64Be (vec bs, 0), x)
           andalso Real.== (F.decodeF64Le (vec (List.rev bs), 0), x))
          handle Overflow => false
      val () = check "0.1 = 0x3FB999999999999A"
                     (f64Is ([0x3F,0xB9,0x99,0x99,0x99,0x99,0x99,0x9A], 0.1))
      val () = check "1/3 = 0x3FD5555555555555"
                     (f64Is ([0x3F,0xD5,0x55,0x55,0x55,0x55,0x55,0x55], 1.0 / 3.0))
      val () = check "low word 0x7FFFFFFF"
                     (f64Is ([0x3F,0xF0,0,0,0x7F,0xFF,0xFF,0xFF],
                             1.0 + 2147483647.0 / 4503599627370496.0))
      val () = check "low word 0x80000000"
                     (f64Is ([0x3F,0xF0,0,0,0x80,0,0,0], 1.0 + 1.0 / 2097152.0))
      val () = check "max finite = 0x7FEFFFFFFFFFFFFF"
                     (f64Is ([0x7F,0xEF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
                             (2.0 - Math.pow (2.0, ~52.0)) * Math.pow (2.0, 1023.0)))
      val () = check "max subnormal = 0x000FFFFFFFFFFFFF"
                     (f64Is ([0,0x0F,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
                             Math.pow (2.0, ~1022.0) - Math.pow (2.0, ~1074.0)))
      val () = check "NaN with only low payload bits"
                     (Real.isNan (F.decodeF64Be (vec [0x7F,0xF0,0,0,0x80,0,0,0], 0))
                      handle Overflow => false)
      val () = check "f64 0.1 round-trips exactly"
                     (Real.== (F.decodeF64Le (F.encodeF64Le 0.1, 0), 0.1)
                      handle Overflow => false)

      (* ---- f16 (half) decode ---- *)
      val () = section "f16 decode"
      val () = check "1.0 = 0x3C00"  (nearAbs tiny (F.decodeF16Be (vec [0x3C,0x00], 0), 1.0))
      val () = check "2.0 = 0x4000"  (nearAbs tiny (F.decodeF16Be (vec [0x40,0x00], 0), 2.0))
      val () = check "-1.0 = 0xBC00" (nearAbs tiny (F.decodeF16Be (vec [0xBC,0x00], 0), ~1.0))
      val () = check "0.5 = 0x3800"  (nearAbs tiny (F.decodeF16Be (vec [0x38,0x00], 0), 0.5))
      val () = check "min subnormal 2^-24"
                     (nearRel 1E~6 (F.decodeF16Be (vec [0x00,0x01], 0), Math.pow (2.0, ~24.0)))
      val () = check "+inf = 0x7C00"
                     (let val x = F.decodeF16Be (vec [0x7C,0x00], 0)
                      in not (Real.isFinite x) andalso x > 0.0 end)
      val () = check "LE 1.0" (nearAbs tiny (F.decodeF16Le (vec [0x00,0x3C], 0), 1.0))

      (* ---- bf16 decode ---- *)
      val () = section "bf16 decode"
      val () = check "1.0 = 0x3F80"  (nearAbs tiny (F.decodeBf16Be (vec [0x3F,0x80], 0), 1.0))
      val () = check "2.0 = 0x4000"  (nearAbs tiny (F.decodeBf16Be (vec [0x40,0x00], 0), 2.0))
      val () = check "-1.0 = 0xBF80" (nearAbs tiny (F.decodeBf16Be (vec [0xBF,0x80], 0), ~1.0))
      val () = check "pi approx = 0x4049 (3.140625)"
                     (nearAbs tiny (F.decodeBf16Be (vec [0x40,0x49], 0), 3.140625))
      val () = check "LE 1.0" (nearAbs tiny (F.decodeBf16Le (vec [0x80,0x3F], 0), 1.0))

      (* ---- encode: known bit patterns ---- *)
      val () = section "encode (known bit patterns)"
      val () = checkIntList "encodeF32Be 1.0"  ([0x3F,0x80,0,0], bytesOf (F.encodeF32Be 1.0))
      val () = checkIntList "encodeF32Be -1.0" ([0xBF,0x80,0,0], bytesOf (F.encodeF32Be ~1.0))
      val () = checkIntList "encodeF32Be 2.0"  ([0x40,0,0,0], bytesOf (F.encodeF32Be 2.0))
      val () = checkIntList "encodeF32Le 1.0"  ([0,0,0x80,0x3F], bytesOf (F.encodeF32Le 1.0))
      val () = checkIntList "encodeF64Be 1.0"  ([0x3F,0xF0,0,0,0,0,0,0], bytesOf (F.encodeF64Be 1.0))
      val () = checkIntList "encodeF16Be 1.0"  ([0x3C,0x00], bytesOf (F.encodeF16Be 1.0))
      val () = checkIntList "encodeBf16Be 1.0" ([0x3F,0x80], bytesOf (F.encodeBf16Be 1.0))

      (* the same bytes for a NaN of either sign *)
      val nan = F.decodeF32Be (vec [0x7F,0xC0,0,0], 0)
      val nans = [Real.copySign (nan, 1.0), Real.copySign (nan, ~1.0)]
      fun nanIs name (bs, enc) =
          List.app (fn n => checkIntList name (bs, bytesOf (enc n))) nans
      val () = nanIs "encodeF16Be NaN"  ([0x7E,0x00], F.encodeF16Be)
      val () = nanIs "encodeBf16Be NaN" ([0x7F,0xC0], F.encodeBf16Be)
      val () = nanIs "encodeF32Be NaN"  ([0x7F,0xC0,0,0], F.encodeF32Be)
      val () = nanIs "encodeF32Le NaN"  ([0,0,0xC0,0x7F], F.encodeF32Le)
      val () = nanIs "encodeF64Be NaN"  ([0x7F,0xF8,0,0,0,0,0,0], F.encodeF64Be)
      val () = checkIntList "encodeF32Be -0.0 keeps its sign" ([0x80,0,0,0], bytesOf (F.encodeF32Be (~0.0)))
      val () = checkIntList "encodeF32Be -inf keeps its sign" ([0xFF,0x80,0,0], bytesOf (F.encodeF32Be Real.negInf))

      (* ---- round-trip decode(encode x) ~= x ---- *)
      val () = section "round-trip"
      fun rtF32 x  = nearRel 1E~6 (F.decodeF32Le (F.encodeF32Le x, 0), x)
      fun rtF64 x  = nearRel 1E~12 (F.decodeF64Le (F.encodeF64Le x, 0), x)
      fun rtF16 x  = nearRel 1E~2 (F.decodeF16Le (F.encodeF16Le x, 0), x)
      fun rtBf16 x = nearRel 5E~2 (F.decodeBf16Le (F.encodeBf16Le x, 0), x)
      val () = check "f32 3.14159"   (rtF32 3.14159)
      val () = check "f32 -0.001"    (rtF32 ~0.001)
      val () = check "f32 12345.6"   (rtF32 12345.6)
      val () = check "f64 pi"        (rtF64 Math.pi)
      val () = check "f64 -1.0e100"  (rtF64 (~1.0e100))
      val () = check "f16 1.5"       (rtF16 1.5)
      val () = check "f16 -0.25"     (rtF16 ~0.25)
      val () = check "bf16 100.0"    (rtBf16 100.0)

      (* format-as-value API, bulk codecs, exact tables and laws *)
      val () = FormatTests.run ()
    in
      Harness.run ()
    end
end
