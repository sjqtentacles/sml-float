(* Tests for the format-as-value API, the bulk codecs, the bit-pattern and
   precision helpers, and exact edge tables for all of it plus the sixteen
   fixed-name functions.

   Nothing here prints a real. Reals are compared bit for bit (`sameBits`:
   equal and of the same sign, so +0.0 differs from -0.0); every NaN compares
   equal to every other NaN, since the library keeps no payload.
   Exhaustive and seeded laws report a failure count, so the output is short
   and the same on both compilers. *)

structure FormatTests =
struct
  open Harness
  structure F = Float

  (* ---- helpers ---- *)

  (* 2^n by repeated doubling or halving: exact, and independent of the
     library's own table. Below 2^-1022 it is one product of two normal
     numbers, so that no subnormal is ever an operand here *)
  fun p2 n =
      let fun up (k, x) = if k = 0 then x else up (k - 1, x * 2.0)
          fun down (k, x) = if k = 0 then x else down (k - 1, x * 0.5)
      in if n >= 0 then up (n, 1.0)
         else if n >= ~1022 then down (~n, 1.0)
         else down (1022, 1.0) * down (~n - 1022, 1.0) end

  fun vec (bs : int list) = Word8Vector.fromList (List.map Word8.fromInt bs)
  fun bytesOf v = Word8Vector.foldr (fn (b, acc) => Word8.toInt b :: acc) [] v
  fun revVec v =
      let val n = Word8Vector.length v
      in Word8Vector.tabulate (n, fn i => Word8Vector.sub (v, n - 1 - i)) end

  fun sameBits (a : real, b : real) =
      if Real.isNan a then Real.isNan b
      else Real.== (a, b) andalso Real.signBit a = Real.signBit b

  (* big-endian bytes of the low `n` bytes of a word *)
  fun beBytes n (w : Word32.word) =
      Word8Vector.tabulate (n, fn i =>
        Word8.fromInt (Word32.toInt
          (Word32.andb (Word32.>> (w, Word.fromInt (8 * (n - 1 - i))), 0wxFF))))
  fun be64 (hi, lo) = Word8Vector.concat [beBytes 4 hi, beBytes 4 lo]

  (* number of i in [0, n) for which the law fails or raises *)
  fun countFail (n, law : int -> bool) =
      let fun go (i, c) =
              if i >= n then c
              else go (i + 1, if (law i handle _ => false) then c else c + 1)
      in go (0, 0) end
  fun law name (n, f) = checkInt name (0, countFail (n, f))

  fun raisesSubscript (thunk : unit -> 'a) =
      (ignore (thunk ()); false) handle Subscript => true | _ => false
  fun raisesSize (thunk : unit -> 'a) =
      (ignore (thunk ()); false) handle Size => true | _ => false

  (* 32-bit linear congruential generator (multiplier and increment of
     Knuth, TAOCP vol. 2, section 3.3.4, table 1, line 26); the high 16 bits
     of two steps make one word. The seed is a constant. *)
  fun mkRng (seed : Word32.word) =
      let val s = ref seed
          fun step () = (s := !s * 0w1664525 + 0w1013904223; Word32.>> (!s, 0w16))
      in fn () => let val a = step () val b = step ()
                  in Word32.orb (Word32.<< (a, 0w16), b) end
      end

  (* ---- the four widths, old names and new API side by side ---- *)

  type width =
       { name : string, fmt : F.format, size : int,
         decBe : Word8Vector.vector * int -> real,
         decLe : Word8Vector.vector * int -> real,
         encBe : real -> Word8Vector.vector,
         encLe : real -> Word8Vector.vector }

  val w16 : width = { name = "f16", fmt = F.F16, size = 2,
                      decBe = F.decodeF16Be, decLe = F.decodeF16Le,
                      encBe = F.encodeF16Be, encLe = F.encodeF16Le }
  val wb16 : width = { name = "bf16", fmt = F.BF16, size = 2,
                       decBe = F.decodeBf16Be, decLe = F.decodeBf16Le,
                       encBe = F.encodeBf16Be, encLe = F.encodeBf16Le }
  val w32 : width = { name = "f32", fmt = F.F32, size = 4,
                      decBe = F.decodeF32Be, decLe = F.decodeF32Le,
                      encBe = F.encodeF32Be, encLe = F.encodeF32Le }
  val w64 : width = { name = "f64", fmt = F.F64, size = 8,
                      decBe = F.decodeF64Be, decLe = F.decodeF64Le,
                      encBe = F.encodeF64Be, encLe = F.encodeF64Le }
  val widths = [w16, wb16, w32, w64]

  (* Does the pattern `be` (big-endian bytes) decode to exactly `x`, and `x`
     encode to exactly `be`, through every entry point? *)
  fun exactBoth (w : width) (be : Word8Vector.vector, x : real) =
      let val le = revVec be
          val fmt = #fmt w
      in
        sameBits (#decBe w (be, 0), x)
        andalso sameBits (#decLe w (le, 0), x)
        andalso sameBits (F.decode (fmt, F.BE) (be, 0), x)
        andalso sameBits (F.decode (fmt, F.LE) (le, 0), x)
        andalso #encBe w x = be
        andalso #encLe w x = le
        andalso F.encode (fmt, F.BE) x = be
        andalso F.encode (fmt, F.LE) x = le
      end

  (* Does `x` encode to `be` (a narrowing: decode need not give x back)? *)
  fun encodesTo (w : width) (x : real, be : Word8Vector.vector) =
      let val le = revVec be
          val fmt = #fmt w
      in
        #encBe w x = be andalso #encLe w x = le
        andalso F.encode (fmt, F.BE) x = be
        andalso F.encode (fmt, F.LE) x = le
      end

  (* The same through the format-as-value API only. Used for the one input
     on which the fixed-name narrowing encoders differ between compilers: the
     binary64 value just below half the smallest subnormal of the target.
     They scale it to 0.5 - 2^-54 and call `Real.toLargeInt TO_NEAREST`, which
     gives 0 under MLton and 1 under Poly/ML 5.9.2. *)
  fun encodesToNew (w : width) (x : real, be : Word8Vector.vector) =
      F.encode (#fmt w, F.BE) x = be andalso F.encode (#fmt w, F.LE) x = revVec be

  (* ---- edge tables ---- *)

  (* Small functions on purpose: Poly/ML 5.7.1 has trouble with long
     functions full of real arithmetic. *)
  val inf = Real.posInf
  val ninf = Real.negInf
  val nzero = ~1.0 * 0.0

  fun edgeTbl (w : width) rows =
      List.app (fn (label, bs, x) =>
                  check (#name w ^ " " ^ label) (exactBoth w (vec bs, x)))
               rows

  fun edges16 () =
        edgeTbl w16
          [("+0 = 0000", [0x00,0x00], 0.0),
           ("-0 = 8000", [0x80,0x00], nzero),
           ("min subnormal 2^-24 = 0001", [0x00,0x01], p2 ~24),
           ("max subnormal = 03FF", [0x03,0xFF], 1023.0 * p2 ~24),
           ("min normal 2^-14 = 0400", [0x04,0x00], p2 ~14),
           ("max finite 65504 = 7BFF", [0x7B,0xFF], 65504.0),
           ("-max finite = FBFF", [0xFB,0xFF], ~65504.0),
           ("1 + 2^-10 = 3C01", [0x3C,0x01], 1.0 + p2 ~10),
           ("+inf = 7C00", [0x7C,0x00], inf),
           ("-inf = FC00", [0xFC,0x00], ninf)]

  fun edgesBf16 () =
        edgeTbl wb16
          [("+0 = 0000", [0x00,0x00], 0.0),
           ("-0 = 8000", [0x80,0x00], nzero),
           ("min subnormal 2^-133 = 0001", [0x00,0x01], p2 ~133),
           ("max subnormal = 007F", [0x00,0x7F], 127.0 * p2 ~133),
           ("min normal 2^-126 = 0080", [0x00,0x80], p2 ~126),
           ("max finite = 7F7F", [0x7F,0x7F], (2.0 - p2 ~7) * p2 127),
           ("-max finite = FF7F", [0xFF,0x7F], ~ ((2.0 - p2 ~7) * p2 127)),
           ("1 + 2^-7 = 3F81", [0x3F,0x81], 1.0 + p2 ~7),
           ("+inf = 7F80", [0x7F,0x80], inf),
           ("-inf = FF80", [0xFF,0x80], ninf)]

  fun edges32 () =
        edgeTbl w32
          [("+0 = 00000000", [0,0,0,0], 0.0),
           ("-0 = 80000000", [0x80,0,0,0], nzero),
           ("min subnormal 2^-149 = 00000001", [0,0,0,1], p2 ~149),
           ("max subnormal = 007FFFFF", [0x00,0x7F,0xFF,0xFF], 8388607.0 * p2 ~149),
           ("min normal 2^-126 = 00800000", [0x00,0x80,0,0], p2 ~126),
           ("max finite = 7F7FFFFF", [0x7F,0x7F,0xFF,0xFF], (2.0 - p2 ~23) * p2 127),
           ("-max finite = FF7FFFFF", [0xFF,0x7F,0xFF,0xFF], ~ ((2.0 - p2 ~23) * p2 127)),
           ("1 + 2^-23 = 3F800001", [0x3F,0x80,0,1], 1.0 + p2 ~23),
           ("16777215 = 4B7FFFFF", [0x4B,0x7F,0xFF,0xFF], 16777215.0),
           ("+inf = 7F800000", [0x7F,0x80,0,0], inf),
           ("-inf = FF800000", [0xFF,0x80,0,0], ninf)]

  fun edges64 () =
        edgeTbl w64
          [("+0", [0,0,0,0,0,0,0,0], 0.0),
           ("-0 = 8000000000000000", [0x80,0,0,0,0,0,0,0], nzero),
           ("min subnormal 2^-1074", [0,0,0,0,0,0,0,1], p2 ~1074),
           ("max subnormal = 000FFFFFFFFFFFFF", [0,0x0F,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
            p2 ~1022 - p2 ~1074),
           ("subnormal 2^-1043 = 0000000080000000", [0,0,0,0,0x80,0,0,0], p2 ~1043),
           ("min normal 2^-1022 = 0010000000000000", [0,0x10,0,0,0,0,0,0], p2 ~1022),
           ("max finite = 7FEFFFFFFFFFFFFF", [0x7F,0xEF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
            (2.0 - p2 ~52) * p2 1023),
           ("-max finite = FFEFFFFFFFFFFFFF", [0xFF,0xEF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
            ~ ((2.0 - p2 ~52) * p2 1023)),
           ("1 + 2^-52 = 3FF0000000000001", [0x3F,0xF0,0,0,0,0,0,1], 1.0 + p2 ~52),
           ("2^53 - 1 = 433FFFFFFFFFFFFF", [0x43,0x3F,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
            p2 53 - 1.0),
           ("1 + 2^-21 = 3FF0000080000000", [0x3F,0xF0,0,0,0x80,0,0,0], 1.0 + p2 ~21),
           ("+inf = 7FF0000000000000", [0x7F,0xF0,0,0,0,0,0,0], inf),
           ("-inf = FFF0000000000000", [0xFF,0xF0,0,0,0,0,0,0], ninf)]

  fun edgeTables () =
      ( section "edge tables (exact, every entry point)"
      ; edges16 (); edgesBf16 (); edges32 (); edges64 () )

  (* ---- narrowing: ties and thresholds ---- *)

  fun narrowTbl (w : width) rows =
      List.app (fn (label, x, bs) =>
                  check (#name w ^ " " ^ label) (encodesTo w (x, vec bs)))
               rows

  fun narrow32 () =
        narrowTbl w32
          [("1 + 2^-24 ties down to 3F800000", 1.0 + p2 ~24, [0x3F,0x80,0,0]),
           ("1 + 3*2^-24 ties up to 3F800002", 1.0 + 3.0 * p2 ~24, [0x3F,0x80,0,2]),
           ("1 + 2^-24 + 2^-52 rounds up to 3F800001", 1.0 + p2 ~24 + p2 ~52, [0x3F,0x80,0,1]),
           ("2 - 2^-24 carries to 40000000", 2.0 - p2 ~24, [0x40,0,0,0]),
           ("2^-150 ties down to zero", p2 ~150, [0,0,0,0]),
           ("-(2^-150) ties to negative zero", ~ (p2 ~150), [0x80,0,0,0]),
           ("3*2^-150 ties up to 00000002", 3.0 * p2 ~150, [0,0,0,2]),
           ("2^-150 + 2^-200 rounds up to 00000001", p2 ~150 + p2 ~200, [0,0,0,1]),
           ("2^-126 - 2^-150 rounds up to min normal", p2 ~126 - p2 ~150, [0x00,0x80,0,0]),
           ("2^128 - 2^103 ties to +inf", p2 128 - p2 103, [0x7F,0x80,0,0]),
           ("just below 2^128 - 2^103 is max finite",
            (p2 128 - p2 103) - p2 75, [0x7F,0x7F,0xFF,0xFF]),
           ("2^200 overflows to +inf", p2 200, [0x7F,0x80,0,0]),
           ("-(2^200) overflows to -inf", ~ (p2 200), [0xFF,0x80,0,0]),
           ("2^-1074 underflows to zero", p2 ~1074, [0,0,0,0])]

  fun narrow16 () =
        narrowTbl w16
          [("65520 ties to +inf", 65520.0, [0x7C,0x00]),
           ("just below 65520 is max finite", 65520.0 - p2 ~37, [0x7B,0xFF]),
           ("-65520 ties to -inf", ~65520.0, [0xFC,0x00]),
           ("2^-25 ties down to zero", p2 ~25, [0x00,0x00]),
           ("3*2^-25 ties up to 0002", 3.0 * p2 ~25, [0x00,0x02]),
           ("2^-25 + 2^-70 rounds up to 0001", p2 ~25 + p2 ~70, [0x00,0x01]),
           ("1 + 2^-11 ties down to 3C00", 1.0 + p2 ~11, [0x3C,0x00]),
           ("1 + 3*2^-11 ties up to 3C02", 1.0 + 3.0 * p2 ~11, [0x3C,0x02]),
           ("2 - 2^-11 carries to 4000", 2.0 - p2 ~11, [0x40,0x00]),
           ("2^-14 - 2^-25 rounds up to min normal", p2 ~14 - p2 ~25, [0x04,0x00]),
           ("0.1 is 2E66", 0.1, [0x2E,0x66])]

  fun narrowBf16 () =
        narrowTbl wb16
          [("1 + 2^-8 ties down to 3F80", 1.0 + p2 ~8, [0x3F,0x80]),
           ("1 + 3*2^-8 ties up to 3F82", 1.0 + 3.0 * p2 ~8, [0x3F,0x82]),
           ("2 - 2^-8 carries to 4000", 2.0 - p2 ~8, [0x40,0x00]),
           ("2^128 - 2^119 ties to +inf", p2 128 - p2 119, [0x7F,0x80]),
           ("just below 2^128 - 2^119 is max finite",
            (p2 128 - p2 119) - p2 75, [0x7F,0x7F]),
           ("2^-134 ties down to zero", p2 ~134, [0x00,0x00]),
           ("3*2^-134 ties up to 0002", 3.0 * p2 ~134, [0x00,0x02]),
           ("pi is 4049", Math.pi, [0x40,0x49])]

  fun narrowHalf () =
        List.app (fn (w : width, half) =>
                    check (#name w ^ " encode: just below half the smallest subnormal is zero")
                          (encodesToNew w (half - half * p2 ~53, vec (List.tabulate (#size w, fn _ => 0)))
                           andalso encodesToNew w (~ (half - half * p2 ~53),
                                                   vec (0x80 :: List.tabulate (#size w - 1, fn _ => 0)))
                           andalso encodesToNew w (half + half * p2 ~52,
                                                   vec (List.tabulate (#size w - 1, fn _ => 0) @ [1]))))
                 [(w16, p2 ~25), (wb16, p2 ~134), (w32, p2 ~150)]

  fun narrow64 () =
        narrowTbl w64
          [("0.1 is 3FB999999999999A", 0.1, [0x3F,0xB9,0x99,0x99,0x99,0x99,0x99,0x9A]),
           ("-1/3 is BFD5555555555555", ~1.0 / 3.0,
            [0xBF,0xD5,0x55,0x55,0x55,0x55,0x55,0x55])]

  fun narrowing () =
      ( section "narrowing (ties to even, thresholds)"
      ; narrow32 (); narrow16 (); narrowBf16 (); narrowHalf (); narrow64 () )

  (* ---- NaN ---- *)

  fun nans () =
      let
        val () = section "NaN (one value in, one pattern out)"
        val nan = F.decodeF32Be (vec [0x7F,0xC0,0,0], 0)
        val both = [Real.copySign (nan, 1.0), Real.copySign (nan, ~1.0)]
        fun enc (w : width, bs) =
            check (#name w ^ " every NaN encodes as the positive quiet NaN")
                  (List.all (fn n => encodesTo w (n, vec bs)) both)
        fun dec (w : width, patterns) =
            check (#name w ^ " signalling, negative and payload NaNs decode to NaN")
                  (List.all (fn bs =>
                               Real.isNan (#decBe w (vec bs, 0))
                               andalso Real.isNan (#decLe w (revVec (vec bs), 0))
                               andalso Real.isNan (F.decode (#fmt w, F.BE) (vec bs, 0))
                               andalso Real.isNan (F.decode (#fmt w, F.LE) (revVec (vec bs), 0)))
                            patterns)
      in
        enc (w16, [0x7E,0x00]);
        enc (wb16, [0x7F,0xC0]);
        enc (w32, [0x7F,0xC0,0,0]);
        enc (w64, [0x7F,0xF8,0,0,0,0,0,0]);
        dec (w16, [[0x7C,0x01], [0xFE,0x00], [0x7F,0xFF], [0xFD,0x55]]);
        dec (wb16, [[0x7F,0x81], [0xFF,0xC0], [0x7F,0xFF], [0xFF,0xAA]]);
        dec (w32, [[0x7F,0x80,0,1], [0xFF,0xC0,0,0], [0x7F,0xFF,0xFF,0xFF], [0xFF,0x80,0x01,0]]);
        dec (w64, [[0x7F,0xF0,0,0,0,0,0,1], [0xFF,0xF8,0,0,0,0,0,0],
                   [0x7F,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF], [0xFF,0xF0,0,0,0x80,0,0,0]]);
        check "toBits of NaN is 7E00 / 7FC0 / 7FC00000 / 7FF80000:00000000"
              (List.all (fn n => F.toBits16 n = 0wx7E00 andalso F.toBitsBf16 n = 0wx7FC0
                                 andalso F.toBits32 n = 0wx7FC00000
                                 andalso F.toBits64 n = (0wx7FF80000, 0w0)) both)
      end

  (* ---- bounds ---- *)

  fun bounds () =
      let
        val () = section "bounds (Subscript, NONE, nothing else)"
        val big = ref (valOf Int.maxInt)
        val small = ref (valOf Int.minInt)
        fun oldOk (w : width) =
            let val n = #size w
                val v = Word8Vector.tabulate (n + 2, fn _ => 0w0)
                val short = Word8Vector.tabulate (n - 1, fn _ => 0w0)
                fun bad dec = raisesSubscript (fn () => dec (short, 0))
                              andalso raisesSubscript (fn () => dec (v, ~1))
                              andalso raisesSubscript (fn () => dec (v, n + 2))
                              andalso raisesSubscript (fn () => dec (v, 3))
                              andalso raisesSubscript (fn () => dec (vec [], 0))
                fun good dec = sameBits (dec (v, 2), 0.0)
            in bad (#decBe w) andalso bad (#decLe w)
               andalso good (#decBe w) andalso good (#decLe w)
            end
        fun newOk (w : width) =
            let val n = #size w
                val v = Word8Vector.tabulate (n + 2, fn _ => 0w0)
                val short = Word8Vector.tabulate (n - 1, fn _ => 0w0)
                val a = Word8Array.array (n + 2, 0w0)
                fun one ord =
                    let val dec = F.decode (#fmt w, ord)
                        val opt = F.decodeOpt (#fmt w, ord)
                        val arr = F.decodeArr (#fmt w, ord)
                        val offs = [~1, 3, n + 2, !big, !big - 1, !big - n, !small, !small + 1]
                    in
                      raisesSubscript (fn () => dec (short, 0))
                      andalso raisesSubscript (fn () => dec (vec [], 0))
                      andalso not (isSome (opt (short, 0)))
                      andalso not (isSome (opt (vec [], 0)))
                      andalso List.all (fn i => raisesSubscript (fn () => dec (v, i))) offs
                      andalso List.all (fn i => not (isSome (opt (v, i)))) offs
                      andalso List.all (fn i => raisesSubscript (fn () => arr (a, i))) offs
                      andalso sameBits (dec (v, 2), 0.0)
                      andalso sameBits (arr (a, 2), 0.0)
                      andalso (case opt (v, 2) of SOME x => sameBits (x, 0.0) | NONE => false)
                      andalso (case opt (v, 0) of SOME x => sameBits (x, 0.0) | NONE => false)
                    end
            in one F.BE andalso one F.LE end
        fun intoOk (w : width) =
            let val n = #size w
                fun one ord =
                    let val a = Word8Array.array (n + 2, 0wxEE)
                        val put = F.encodeInto (#fmt w, ord)
                        val offs = [~1, 3, n + 2, !big, !big - n, !small]
                        fun untouched () =
                            Word8Array.foldl (fn (b, ok) => ok andalso b = 0wxEE) true a
                    in
                      List.all (fn i => raisesSubscript (fn () => put (a, i, 1.0))) offs
                      andalso untouched ()
                      andalso (put (a, 2, 1.0);
                               Word8Array.sub (a, 0) = 0wxEE andalso Word8Array.sub (a, 1) = 0wxEE
                               andalso Word8ArraySlice.vector (Word8ArraySlice.slice (a, 2, NONE))
                                       = F.encode (#fmt w, ord) 1.0)
                    end
            in one F.BE andalso one F.LE end
      in
        List.app (fn w => check (#name w ^ " fixed names: short input, bad offsets")
                                (oldOk w)) widths;
        List.app (fn w => check (#name w ^ " decode/decodeOpt/decodeArr: bad and extreme offsets")
                                (newOk w)) widths;
        List.app (fn w => check (#name w ^ " encodeInto: bad offsets write nothing")
                                (intoOk w)) widths;
        checkIntList "byteSize" ([2, 2, 4, 8], List.map (fn (w : width) => F.byteSize (#fmt w)) widths);
        checkStringList "formatName" (["f16", "bf16", "f32", "f64"],
                                      List.map (fn (w : width) => F.formatName (#fmt w)) widths)
      end

  (* ---- exhaustive 16-bit laws ---- *)

  fun exhaustive16 (w : width, fromBits, toBits, maxFin : int, infPat : int) =
      let
        val () = section (#name w ^ ": all 65,536 patterns (failure counts)")
        val fmt = #fmt w
        val nm = #name w
        val decN = F.decode (fmt, F.BE)
        val decNL = F.decode (fmt, F.LE)
        val encN = F.encode (fmt, F.BE)
        val encNL = F.encode (fmt, F.LE)
        fun pat i = beBytes 2 (Word32.fromInt i)
        val canon = #encBe w (F.decodeF32Be (vec [0x7F,0xC0,0,0], 0))
        fun isNanPat i = (i mod 32768) > infPat
        fun value i = #decBe w (pat i, 0)
        val dup = F.nextUp F.F64
        val ddown = F.nextDown F.F64
      in
        law (nm ^ " fixed names: encode (decode b) = b, NaN to the quiet NaN")
            (65536, fn i =>
               let val b = pat i
                   val back = #encBe w (#decBe w (b, 0))
               in if isNanPat i then back = canon else back = b end);
        law (nm ^ " fixed names: Le is Be byte-reversed, both directions")
            (65536, fn i =>
               let val b = pat i
                   val x = #decBe w (b, 0)
               in sameBits (#decLe w (revVec b, 0), x)
                  andalso #encLe w x = revVec (#encBe w x)
               end);
        law (nm ^ " decode agrees with the fixed names, bit for bit")
            (65536, fn i =>
               let val b = pat i
                   val x = #decBe w (b, 0)
               in sameBits (decN (b, 0), x) andalso sameBits (decNL (revVec b, 0), x)
                  andalso sameBits (fromBits (Word32.fromInt i), x)
                  andalso Real.isNan x = isNanPat i
               end);
        law (nm ^ " encode agrees with the fixed names")
            (65536, fn i =>
               let val x = value i
                   val b = #encBe w x
               in encN x = b andalso encNL x = revVec b
                  andalso beBytes 2 (toBits x) = b
               end);
        law (nm ^ " toBits (fromBits p) = p for non-NaN p")
            (65536, fn i => isNanPat i orelse toBits (fromBits (Word32.fromInt i)) = Word32.fromInt i);
        law (nm ^ " every value fits and is a fixed point of roundTo")
            (65536, fn i =>
               let val x = value i
               in F.fits fmt x andalso sameBits (F.roundTo fmt x, x) end);
        law (nm ^ " positive values increase with the pattern")
            (infPat, fn i => value i < value (i + 1));
        law (nm ^ " nextUp steps to the next pattern")
            (infPat, fn i => sameBits (F.nextUp fmt (value i), value (i + 1))
                             andalso sameBits (F.nextUp fmt (value (32768 + i + 1)),
                                               value (32768 + i)));
        law (nm ^ " nextDown steps to the previous pattern")
            (infPat, fn i => sameBits (F.nextDown fmt (value (i + 1)), value i)
                             andalso sameBits (F.nextDown fmt (value (32768 + i)),
                                               value (32768 + i + 1)));
        law (nm ^ " ulp is the gap to the next value")
            (maxFin, fn i => Real.== (F.ulp fmt (value i), value (i + 1) - value i)
                             andalso Real.== (F.ulp fmt (value (32768 + i)),
                                              value (i + 1) - value i));
        (* the midpoint of neighbours a < b goes to the even pattern; one
           binary64 step either side of it goes to the nearer neighbour *)
        law (nm ^ " midpoints round to even, their binary64 neighbours to nearest")
            (maxFin + 1, fn i =>
               let val a = value i
                   val b = if i < maxFin then value (i + 1) else a + (a - value (i - 1))
                   val m = (a + b) / 2.0
                   val lo = pat i
                   val hi = pat (i + 1)
                   val even = if i mod 2 = 0 then lo else hi
                   fun neg v = Word8Vector.fromList
                                 [Word8.orb (Word8Vector.sub (v, 0), 0wx80), Word8Vector.sub (v, 1)]
               in
                 m > a andalso m < b
                 andalso encodesTo w (m, even)
                 andalso encodesTo w (dup m, hi)
                 andalso (if i = 0 then encodesToNew w else encodesTo w) (ddown m, lo)
                 andalso encodesTo w (~ m, neg even)
                 andalso encodesTo w (~ (dup m), neg hi)
                 andalso (if i = 0 then encodesToNew w else encodesTo w) (~ (ddown m), neg lo)
                 andalso not (F.fits fmt m)
                 andalso sameBits (F.roundTo fmt m, #decBe w (even, 0))
                 andalso sameBits (F.nextUp fmt m, #decBe w (hi, 0))
                 andalso sameBits (F.nextDown fmt m, a)
               end)
      end

  (* ---- seeded 32- and 64-bit laws ---- *)

  val samples = 20000

  fun seeded32 () =
      let
        val () = section "f32: 20,000 seeded patterns (failure counts)"
        val rng = mkRng 0wx2545F491
        val pats = Vector.tabulate (samples, fn _ => rng ())
        fun p i = Vector.sub (pats, i)
        fun isNanPat w = Word32.andb (w, 0wx7FFFFFFF) > 0wx7F800000
        val canon = vec [0x7F,0xC0,0,0]
        val decN = F.decode (F.F32, F.BE)
        val decNL = F.decode (F.F32, F.LE)
        val encN = F.encode (F.F32, F.BE)
        val encNL = F.encode (F.F32, F.LE)
        val dup = F.nextUp F.F64
        val ddown = F.nextDown F.F64
      in
        law "f32 fixed names: encode (decode b) = b, NaN to the quiet NaN"
            (samples, fn i =>
               let val b = beBytes 4 (p i)
                   val back = F.encodeF32Be (F.decodeF32Be (b, 0))
               in if isNanPat (p i) then back = canon else back = b end);
        law "f32 fixed names: Le is Be byte-reversed, both directions"
            (samples, fn i =>
               let val b = beBytes 4 (p i)
                   val x = F.decodeF32Be (b, 0)
               in sameBits (F.decodeF32Le (revVec b, 0), x)
                  andalso F.encodeF32Le x = revVec (F.encodeF32Be x)
               end);
        law "f32 decode agrees with the fixed names, bit for bit"
            (samples, fn i =>
               let val b = beBytes 4 (p i)
                   val x = F.decodeF32Be (b, 0)
               in sameBits (decN (b, 0), x) andalso sameBits (decNL (revVec b, 0), x)
                  andalso sameBits (F.fromBits32 (p i), x)
               end);
        law "f32 encode agrees with the fixed names"
            (samples, fn i =>
               let val x = F.fromBits32 (p i)
                   val b = F.encodeF32Be x
               in encN x = b andalso encNL x = revVec b
                  andalso beBytes 4 (F.toBits32 x) = b
               end);
        law "f32 toBits32 (fromBits32 p) = p for non-NaN p"
            (samples, fn i => isNanPat (p i) orelse F.toBits32 (F.fromBits32 (p i)) = p i);
        law "f32 nextUp and nextDown step one pattern"
            (samples, fn i =>
               let val w = Word32.andb (p i, 0wx7FFFFFFF)
               in w >= 0wx7F800000
                  orelse (sameBits (F.nextUp F.F32 (F.fromBits32 w), F.fromBits32 (w + 0w1))
                          andalso sameBits (F.nextDown F.F32 (F.fromBits32 (w + 0w1)), F.fromBits32 w)
                          andalso Real.== (F.ulp F.F32 (F.fromBits32 w),
                                           (if w + 0w1 = 0wx7F800000 then p2 104
                                            else F.fromBits32 (w + 0w1) - F.fromBits32 w)))
               end);
        law "f32 midpoints round to even, their binary64 neighbours to nearest"
            (samples, fn i =>
               let val w = Word32.andb (p i, 0wx7FFFFFFF)
               in w >= 0wx7F7FFFFF
                  orelse
                  let val a = F.fromBits32 w
                      val b = F.fromBits32 (w + 0w1)
                      val m = (a + b) / 2.0
                      val lo = beBytes 4 w
                      val hi = beBytes 4 (w + 0w1)
                      val even = if Word32.andb (w, 0w1) = 0w0 then lo else hi
                  in encodesTo w32 (m, even) andalso encodesTo w32 (dup m, hi)
                     andalso (if w = 0w0 then encodesToNew w32 else encodesTo w32) (ddown m, lo)
                     andalso not (F.fits F.F32 m)
                  end
               end)
      end

  (* a binary64 pattern whose exponent lies within `span` of 2^0, so that
     narrowing to the smaller formats meets normal, subnormal, underflow and
     overflow cases instead of almost always overflowing *)
  fun nearOne rng span =
      let val hi = rng ()
          val lo = rng ()
          val e = 1023 - span + Word32.toInt (Word32.mod (Word32.>> (rng (), 0w8),
                                                          Word32.fromInt (2 * span + 1)))
          val hi' = Word32.orb (Word32.andb (hi, 0wx800FFFFF),
                                Word32.<< (Word32.fromInt e, 0w20))
      in (hi', lo) end

  fun seeded64 () =
      let
        val () = section "f64: 20,000 seeded patterns (failure counts)"
        val rng = mkRng 0wx9E3779B9
        val pats = Vector.tabulate (samples, fn _ => let val h = rng () in (h, rng ()) end)
        fun p i = Vector.sub (pats, i)
        fun isNanPat (h, l) =
            let val m = Word32.andb (h, 0wx7FFFFFFF)
            in m > 0wx7FF00000 orelse (m = 0wx7FF00000 andalso l <> 0w0) end
        val canon = vec [0x7F,0xF8,0,0,0,0,0,0]
        val decN = F.decode (F.F64, F.BE)
        val decNL = F.decode (F.F64, F.LE)
        val encN = F.encode (F.F64, F.BE)
        val encNL = F.encode (F.F64, F.LE)
        fun narrowLaw (name, w : width, span, seed) =
            let val r = mkRng seed
                val xs = Vector.tabulate (samples, fn _ => F.fromBits64 (nearOne r span))
                val encB = F.encode (#fmt w, F.BE)
                val encL = F.encode (#fmt w, F.LE)
            in
              law name
                  (samples, fn i =>
                     let val x = Vector.sub (xs, i)
                         val b = #encBe w x
                         val y = #decBe w (b, 0)
                     in encB x = b andalso encL x = revVec b
                        andalso #encLe w x = revVec b
                        andalso sameBits (F.roundTo (#fmt w) x, y)
                        andalso F.fits (#fmt w) x = Real.== (x, y)
                        (* the result is one of the two values around x *)
                        andalso (Real.== (x, y)
                                 orelse (y < x andalso sameBits (F.nextUp (#fmt w) x,
                                                                 F.nextUp (#fmt w) y)
                                         andalso sameBits (F.nextDown (#fmt w) x, y))
                                 orelse (y > x andalso sameBits (F.nextDown (#fmt w) x,
                                                                 F.nextDown (#fmt w) y)
                                         andalso sameBits (F.nextUp (#fmt w) x, y)))
                     end)
            end
      in
        law "f64 fixed names: encode (decode b) = b, NaN to the quiet NaN"
            (samples, fn i =>
               let val b = be64 (p i)
                   val back = F.encodeF64Be (F.decodeF64Be (b, 0))
               in if isNanPat (p i) then back = canon else back = b end);
        law "f64 fixed names: Le is Be byte-reversed, both directions"
            (samples, fn i =>
               let val b = be64 (p i)
                   val x = F.decodeF64Be (b, 0)
               in sameBits (F.decodeF64Le (revVec b, 0), x)
                  andalso F.encodeF64Le x = revVec (F.encodeF64Be x)
               end);
        law "f64 decode (encode x) is x, fixed names and new API"
            (samples, fn i =>
               let val x = F.decodeF64Be (be64 (p i), 0)
               in Real.isNan x
                  orelse (Real.== (F.decodeF64Le (F.encodeF64Le x, 0), x)
                          andalso Real.== (decN (encN x, 0), x)
                          andalso Real.== (F.fromBits64 (F.toBits64 x), x))
               end);
        law "f64 decode agrees with the fixed names, bit for bit"
            (samples, fn i =>
               let val b = be64 (p i)
                   val x = F.decodeF64Be (b, 0)
               in sameBits (decN (b, 0), x) andalso sameBits (decNL (revVec b, 0), x)
                  andalso sameBits (F.fromBits64 (p i), x)
               end);
        law "f64 encode agrees with the fixed names"
            (samples, fn i =>
               let val x = F.fromBits64 (p i)
                   val b = F.encodeF64Be x
               in encN x = b andalso encNL x = revVec b
                  andalso be64 (F.toBits64 x) = b
               end);
        law "f64 toBits64 (fromBits64 p) = p for non-NaN p"
            (samples, fn i => isNanPat (p i) orelse F.toBits64 (F.fromBits64 (p i)) = p i);
        law "f64 subnormal patterns round-trip through both implementations"
            (samples, fn i =>
               let val (h, l) = p i
                   val q = (Word32.andb (h, 0wx800FFFFF), l)
                   val b = be64 q
                   val x = F.decodeF64Be (b, 0)
               in F.encodeF64Be x = b andalso F.toBits64 x = q
                  andalso sameBits (F.fromBits64 q, x)
               end);
        law "f64 nextUp then nextDown returns to the start"
            (samples, fn i =>
               let val x = F.fromBits64 (p i)
               in Real.isNan x orelse not (Real.isFinite x)
                  orelse (F.nextUp F.F64 x > x andalso F.nextDown F.F64 x < x
                          andalso Real.== (F.nextDown F.F64 (F.nextUp F.F64 x), x)
                          andalso Real.== (F.nextUp F.F64 (F.nextDown F.F64 x), x))
               end);
        narrowLaw ("f64 -> f32 narrowing: new API equals fixed names; nearest of two neighbours",
                   w32, 160, 0wx01234567);
        narrowLaw ("f64 -> f16 narrowing: new API equals fixed names; nearest of two neighbours",
                   w16, 30, 0wx089ABCDE);
        narrowLaw ("f64 -> bf16 narrowing: new API equals fixed names; nearest of two neighbours",
                   wb16, 140, 0wx0F0F1E2D);
        narrowLaw ("f64 -> f64: new API equals fixed names", w64, 1000, 0wx13579BDF)
      end

  (* ---- bulk ---- *)

  fun bulk () =
      let
        val () = section "bulk codecs"
        val rng = mkRng 0wx5DEECE66
        val xs = Vector.tabulate (1000, fn i =>
                   if i = 0 then 0.0 else if i = 1 then Real.posInf
                   else if i = 2 then Real.negInf
                   else F.fromBits64 (nearOne rng 20))
        val orders = [F.BE, F.LE]
        fun each f = List.all (fn (w : width) => List.all (fn ord => f (w, ord)) orders) widths
        fun scalarBytes (w : width, ord) v =
            Word8Vector.concat (Vector.foldr (fn (x, acc) => F.encode (#fmt w, ord) x :: acc) [] v)
        fun sameVec (a, b) =
            Vector.length a = Vector.length b
            andalso countFail (Vector.length a,
                               fn i => sameBits (Vector.sub (a, i), Vector.sub (b, i))) = 0
        fun full v = Word8VectorSlice.full v
        val big = ref (valOf Int.maxInt)
      in
        check "encodeMany is the concatenation of encode"
              (each (fn (w, ord) => F.encodeMany (#fmt w, ord) xs = scalarBytes (w, ord) xs));
        check "decodeMany is decode at each offset"
              (each (fn (w, ord) =>
                 let val bytes = scalarBytes (w, ord) xs
                     val n = #size w
                     val got = F.decodeMany (#fmt w, ord) (full bytes)
                     val want = Vector.tabulate (1000, fn j => F.decode (#fmt w, ord) (bytes, j * n))
                 in sameVec (got, want) end));
        check "decodeMany of a slice in the middle of a buffer"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val bytes = Word8Vector.concat
                                   [vec [0xAA,0xBB,0xCC], scalarBytes (w, ord) xs, vec [0xDD]]
                     val sl = Word8VectorSlice.slice (bytes, 3 + 5 * n, SOME (7 * n))
                     val got = F.decodeMany (#fmt w, ord) sl
                     val want = Vector.tabulate (7, fn j =>
                                  F.roundTo (#fmt w) (Vector.sub (xs, 5 + j)))
                 in sameVec (got, want) end));
        check "empty input gives empty output"
              (each (fn (w, ord) =>
                 Vector.length (F.decodeMany (#fmt w, ord) (full (vec []))) = 0
                 andalso Word8Vector.length (F.encodeMany (#fmt w, ord) (Vector.fromList [])) = 0));
        check "decodeMany raises Size unless the length is a multiple of the width"
              (each (fn (w, ord) =>
                 List.all (fn len =>
                             let val v = Word8Vector.tabulate (len, fn _ => 0w0)
                                 val bad = len mod #size w <> 0
                             in if bad then raisesSize (fn () => F.decodeMany (#fmt w, ord) (full v))
                                else Vector.length (F.decodeMany (#fmt w, ord) (full v)) = len div #size w
                             end)
                          [1, 2, 3, 4, 5, 6, 7, 8, 9, 15, 16, 17]));
        check "decodeInto stores at the destination offset and nowhere else"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val bytes = scalarBytes (w, ord) xs
                     val sl = Word8VectorSlice.slice (bytes, 10 * n, SOME (20 * n))
                     val dst = Array.array (30, 7.0)
                     val () = F.decodeInto (#fmt w, ord) (sl, dst, 4)
                 in countFail (30, fn j =>
                      if j >= 4 andalso j < 24
                      then sameBits (Array.sub (dst, j), F.roundTo (#fmt w) (Vector.sub (xs, 6 + j)))
                      else sameBits (Array.sub (dst, j), 7.0)) = 0
                 end));
        check "decodeInto: bad length or destination raises and stores nothing"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val bytes = scalarBytes (w, ord) xs
                     val sl = Word8VectorSlice.slice (bytes, 0, SOME (20 * n))
                     val odd = Word8VectorSlice.slice (bytes, 0, SOME (20 * n - 1))
                     val dst = Array.array (30, 7.0)
                     val into = F.decodeInto (#fmt w, ord)
                     fun clean () = Array.foldl (fn (x, ok) => ok andalso sameBits (x, 7.0)) true dst
                 in raisesSize (fn () => into (odd, dst, 0))
                    andalso List.all (fn di => raisesSubscript (fn () => into (sl, dst, di)))
                                     [~1, 11, 30, 31, !big, !big - 19]
                    andalso clean ()
                    andalso (into (sl, dst, 10); not (clean ()))
                    andalso (into (Word8VectorSlice.slice (bytes, 0, SOME 0), dst, 30); true)
                 end));
        check "encodeManyInto writes back to back from the offset and nowhere else"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val src = Vector.tabulate (9, fn j => Vector.sub (xs, 40 + j))
                     val a = Word8Array.array (9 * n + 5, 0wxEE)
                     val () = F.encodeManyInto (#fmt w, ord) (a, 3, src)
                 in Word8ArraySlice.vector (Word8ArraySlice.slice (a, 3, SOME (9 * n)))
                    = scalarBytes (w, ord) src
                    andalso List.all (fn i => Word8Array.sub (a, i) = 0wxEE)
                                     [0, 1, 2, 9 * n + 3, 9 * n + 4]
                 end));
        check "encodeManyInto: values that do not fit raise Subscript and write nothing"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val src = Vector.tabulate (9, fn j => Vector.sub (xs, 40 + j))
                     val a = Word8Array.array (9 * n + 5, 0wxEE)
                     val into = F.encodeManyInto (#fmt w, ord)
                     fun clean () = Word8Array.foldl (fn (b, ok) => ok andalso b = 0wxEE) true a
                 in List.all (fn i => raisesSubscript (fn () => into (a, i, src)))
                             [~1, 6, 9 * n + 5, 9 * n + 6, !big, !big - 9 * n]
                    andalso clean ()
                    andalso (into (a, 5, src); not (clean ()))
                    andalso (into (a, 9 * n + 5, Vector.fromList []); true)
                 end));
        check "decodeArr reads what encodeInto wrote"
              (each (fn (w, ord) =>
                 let val n = #size w
                     val a = Word8Array.array (3 * n + 1, 0w0)
                     val put = F.encodeInto (#fmt w, ord)
                     val get = F.decodeArr (#fmt w, ord)
                     val vals = [Math.pi, ~0.375, 1.0E30]
                     val () = List.app (fn (j, x) => put (a, 1 + j * n, x))
                                       (ListPair.zip ([0, 1, 2], vals))
                 in Word8ArraySlice.vector (Word8ArraySlice.slice (a, 1, NONE))
                    = scalarBytes (w, ord) (Vector.fromList vals)
                    andalso List.all (fn (j, x) => sameBits (get (a, 1 + j * n),
                                                             F.roundTo (#fmt w) x))
                                     (ListPair.zip ([0, 1, 2], vals))
                 end))
      end

  (* 120,000 values per width and byte order through the bulk path *)
  fun large () =
      let
        val () = section "large buffers (120,000 values)"
        val n = 120000
        val rng = mkRng 0wx7F4A7C15
        val xs = Vector.tabulate (n, fn _ => F.fromBits64 (nearOne rng 12))
        fun run (w : width, ord, label) =
            check (#name w ^ " " ^ label ^ ": decodeMany (encodeMany xs) = map roundTo xs")
                  (let val bytes = F.encodeMany (#fmt w, ord) xs
                       val back = F.decodeMany (#fmt w, ord) (Word8VectorSlice.full bytes)
                       val dst = Array.array (n, 0.0)
                       val () = F.decodeInto (#fmt w, ord) (Word8VectorSlice.full bytes, dst, 0)
                       val arr = Word8Array.array (n * #size w, 0w0)
                       val () = F.encodeManyInto (#fmt w, ord) (arr, 0, back)
                   in
                     Word8Vector.length bytes = n * #size w
                     andalso Vector.length back = n
                     andalso countFail (n, fn i =>
                               let val want = F.roundTo (#fmt w) (Vector.sub (xs, i))
                               in sameBits (Vector.sub (back, i), want)
                                  andalso sameBits (Array.sub (dst, i), want)
                               end) = 0
                     andalso Word8Array.vector arr = bytes
                   end)
      in
        List.app (fn w => (run (w, F.LE, "LE"); run (w, F.BE, "BE"))) widths
      end

  (* ---- bit patterns and precision helpers ---- *)

  fun bitPatterns () =
      let
        val () = section "bit patterns"
        val () = check "toBits of 1.0: 3C00, 3F80, 3F800000, 3FF00000:00000000"
                       (F.toBits16 1.0 = 0wx3C00 andalso F.toBitsBf16 1.0 = 0wx3F80
                        andalso F.toBits32 1.0 = 0wx3F800000
                        andalso F.toBits64 1.0 = (0wx3FF00000, 0w0))
        val () = check "toBits of -2.5: C100, C020, C0200000, C0040000:00000000"
                       (F.toBits16 ~2.5 = 0wxC100 andalso F.toBitsBf16 ~2.5 = 0wxC020
                        andalso F.toBits32 ~2.5 = 0wxC0200000
                        andalso F.toBits64 ~2.5 = (0wxC0040000, 0w0))
        val () = check "toBits64 0.1 = 3FB99999:9999999A"
                       (F.toBits64 0.1 = (0wx3FB99999, 0wx9999999A))
        val () = check "toBits32 0.1 = 3DCCCCCD (rounded up)" (F.toBits32 0.1 = 0wx3DCCCCCD)
        val () = check "toBits of -0.0 is the sign bit alone"
                       (F.toBits16 nzero = 0wx8000 andalso F.toBitsBf16 nzero = 0wx8000
                        andalso F.toBits32 nzero = 0wx80000000
                        andalso F.toBits64 nzero = (0wx80000000, 0w0))
        val () = check "toBits of +inf and -inf"
                       (F.toBits16 Real.posInf = 0wx7C00 andalso F.toBits16 Real.negInf = 0wxFC00
                        andalso F.toBitsBf16 Real.posInf = 0wx7F80
                        andalso F.toBits32 Real.negInf = 0wxFF800000
                        andalso F.toBits64 Real.posInf = (0wx7FF00000, 0w0)
                        andalso F.toBits64 Real.negInf = (0wxFFF00000, 0w0))
        val () = check "fromBits of known patterns"
                       (sameBits (F.fromBits16 0wx3E00, 1.5)
                        andalso sameBits (F.fromBitsBf16 0wxC049, ~3.140625)
                        andalso sameBits (F.fromBits32 0wx41200000, 10.0)
                        andalso sameBits (F.fromBits64 (0wx40590000, 0w0), 100.0)
                        andalso sameBits (F.fromBits64 (0wx3FB99999, 0wx9999999A), 0.1)
                        andalso sameBits (F.fromBits64 (0wx80000000, 0w0), nzero))
        val () = check "fromBits16 and fromBitsBf16 ignore the high 16 bits"
                       (sameBits (F.fromBits16 0wxFFFF3E00, 1.5)
                        andalso sameBits (F.fromBitsBf16 0wx12343F80, 1.0))
        val () = check "toBits64 crosses the 32-bit boundary of the mantissa"
                       (F.toBits64 (1.0 + p2 ~20) = (0wx3FF00001, 0w0)
                        andalso F.toBits64 (1.0 + p2 ~21) = (0wx3FF00000, 0wx80000000)
                        andalso F.toBits64 (2.0 - p2 ~52) = (0wx3FFFFFFF, 0wxFFFFFFFF)
                        andalso F.toBits64 (p2 ~1074) = (0w0, 0w1)
                        andalso F.toBits64 (p2 ~1022 - p2 ~1074) = (0wx000FFFFF, 0wxFFFFFFFF))
      in () end

  val qnan = F.fromBits32 0wx7FC00000

  fun rounding () =
      let
        val () = section "roundTo, fits, shortestFormat"
        val () = check "roundTo F32 0.1 is the f32 nearest 0.1"
                       (sameBits (F.roundTo F.F32 0.1, 13421773.0 * p2 ~27))
        val () = check "roundTo F16 0.1 is 0x2E66"
                       (sameBits (F.roundTo F.F16 0.1, 1638.0 * p2 ~14))
        val () = check "roundTo BF16 pi is 3.140625"
                       (sameBits (F.roundTo F.BF16 Math.pi, 3.140625))
        val () = check "roundTo F64 is the identity"
                       (sameBits (F.roundTo F.F64 0.1, 0.1)
                        andalso sameBits (F.roundTo F.F64 nzero, nzero)
                        andalso Real.isNan (F.roundTo F.F64 (F.fromBits32 0wx7FC00000)))
        val () = check "roundTo keeps the sign of an underflowed value"
                       (sameBits (F.roundTo F.F16 (~ (p2 ~40)), nzero)
                        andalso sameBits (F.roundTo F.F32 (p2 ~200), 0.0))
        val () = check "roundTo saturates to the infinities"
                       (sameBits (F.roundTo F.F16 1.0E5, Real.posInf)
                        andalso sameBits (F.roundTo F.F32 ~1.0E39, Real.negInf)
                        andalso sameBits (F.roundTo F.BF16 1.0E39, Real.posInf))
        val () = check "fits: exact values"
                       (F.fits F.F16 1.5 andalso F.fits F.F16 65504.0 andalso F.fits F.F16 (p2 ~24)
                        andalso F.fits F.BF16 (p2 100) andalso F.fits F.F32 16777216.0
                        andalso F.fits F.F32 (p2 ~149) andalso F.fits F.F64 0.1)
        val () = check "fits: inexact values"
                       (not (F.fits F.F16 0.1) andalso not (F.fits F.F16 65505.0)
                        andalso not (F.fits F.F16 (p2 ~25)) andalso not (F.fits F.F16 2049.0)
                        andalso not (F.fits F.BF16 1.01) andalso not (F.fits F.BF16 257.0)
                        andalso not (F.fits F.F32 16777217.0) andalso not (F.fits F.F32 0.1)
                        andalso not (F.fits F.F32 (p2 128)) andalso not (F.fits F.F32 (p2 ~150)))
        val nan = qnan
        val () = check "fits: NaN, infinities and both zeros fit every format"
                       (List.all (fn (w : width) =>
                                    List.all (F.fits (#fmt w))
                                             [nan, Real.posInf, Real.negInf, 0.0, nzero])
                                 widths)
        fun sf x = F.formatName (F.shortestFormat x)
        val () = checkStringList "shortestFormat"
                   (["f16", "f16", "f16", "f16", "f16", "f16", "f16",
                     "f32", "f32", "f32", "f32", "f32", "f32",
                     "f64", "f64", "f64", "f64"],
                    (* 2^17 and 2^-30 fit bf16 but not f16: still f32 *)
                    List.map sf [0.0, nzero, 1.5, ~65504.0, p2 ~24, Real.posInf, nan,
                                 100000.0, 65505.0, p2 ~149, 16777215.0, p2 17, p2 ~30,
                                 0.1, 16777217.0, 1.0E300, p2 ~1074])
      in () end

  fun limits () =
      let
        val () = section "maxFinite, minNormal, minSubnormal"
        val () = check "f16" (sameBits (F.maxFinite F.F16, 65504.0)
                              andalso sameBits (F.minNormal F.F16, p2 ~14)
                              andalso sameBits (F.minSubnormal F.F16, p2 ~24))
        val () = check "bf16" (sameBits (F.maxFinite F.BF16, (2.0 - p2 ~7) * p2 127)
                               andalso sameBits (F.minNormal F.BF16, p2 ~126)
                               andalso sameBits (F.minSubnormal F.BF16, p2 ~133))
        val () = check "f32" (sameBits (F.maxFinite F.F32, (2.0 - p2 ~23) * p2 127)
                              andalso sameBits (F.minNormal F.F32, p2 ~126)
                              andalso sameBits (F.minSubnormal F.F32, p2 ~149))
        val () = check "f64" (sameBits (F.maxFinite F.F64, (2.0 - p2 ~52) * p2 1023)
                              andalso sameBits (F.minNormal F.F64, p2 ~1022)
                              andalso sameBits (F.minSubnormal F.F64, p2 ~1074))
      in () end

  fun stepEdges () =
      let
        val () = section "nextUp, nextDown, ulp"
        val nan = qnan
        fun edges (w : width) =
            let val fmt = #fmt w
                val mx = F.maxFinite fmt
                val ms = F.minSubnormal fmt
                val up = F.nextUp fmt
                val dn = F.nextDown fmt
            in
              sameBits (up mx, Real.posInf) andalso sameBits (up Real.posInf, Real.posInf)
              andalso sameBits (up Real.negInf, ~ mx)
              andalso sameBits (up 0.0, ms) andalso sameBits (up nzero, ms)
              andalso sameBits (up (~ ms), nzero)
              andalso sameBits (dn (~ mx), Real.negInf) andalso sameBits (dn Real.negInf, Real.negInf)
              andalso sameBits (dn Real.posInf, mx)
              andalso sameBits (dn 0.0, ~ ms) andalso sameBits (dn nzero, ~ ms)
              andalso sameBits (dn ms, 0.0)
              andalso Real.isNan (up nan) andalso Real.isNan (dn nan)
            end
        val () = List.app (fn w => check (#name w ^ " nextUp/nextDown at zero, the ends and NaN")
                                         (edges w)) widths
        val () = check "f64 nextUp and nextDown around 1.0"
                       (sameBits (F.nextUp F.F64 1.0, 1.0 + p2 ~52)
                        andalso sameBits (F.nextDown F.F64 1.0, 1.0 - p2 ~53))
        val () = check "f64 nextUp and nextDown carry between the two words"
                       (F.toBits64 (F.nextUp F.F64 (F.fromBits64 (0wx3FF00000, 0wxFFFFFFFF)))
                        = (0wx3FF00001, 0w0)
                        andalso F.toBits64 (F.nextDown F.F64 (F.fromBits64 (0wx3FF00001, 0w0)))
                                = (0wx3FF00000, 0wxFFFFFFFF)
                        andalso F.toBits64 (F.nextUp F.F64 (F.fromBits64 (0wxBFF00001, 0w0)))
                                = (0wxBFF00000, 0wxFFFFFFFF))
      in () end

  fun stepBetween () =
      let
        val nan = qnan
        val () = check "nextUp and nextDown of a value between two values of the format"
                       (sameBits (F.nextUp F.F32 0.1, 13421773.0 * p2 ~27)
                        andalso sameBits (F.nextDown F.F32 0.1, 13421772.0 * p2 ~27)
                        andalso sameBits (F.nextUp F.F16 ~0.1, ~1638.0 * p2 ~14)
                        andalso sameBits (F.nextDown F.F16 ~0.1, ~1639.0 * p2 ~14)
                        andalso sameBits (F.nextUp F.F16 1.0E10, Real.posInf)
                        andalso sameBits (F.nextDown F.F16 1.0E10, 65504.0)
                        andalso sameBits (F.nextUp F.F16 ~1.0E10, ~65504.0)
                        andalso sameBits (F.nextUp F.F32 (~ (p2 ~300)), nzero)
                        andalso sameBits (F.nextDown F.F32 (p2 ~300), 0.0)
                        andalso sameBits (F.nextUp F.F32 (p2 ~300), p2 ~149))
        val () = check "ulp at 1.0 is the machine epsilon of each format"
                       (sameBits (F.ulp F.F16 1.0, p2 ~10) andalso sameBits (F.ulp F.BF16 1.0, p2 ~7)
                        andalso sameBits (F.ulp F.F32 1.0, p2 ~23)
                        andalso sameBits (F.ulp F.F64 1.0, p2 ~52))
        val () = check "ulp: sign, zero, subnormal range, top binade, out of range, inf, NaN"
                       (sameBits (F.ulp F.F32 ~1.5, p2 ~23)
                        andalso sameBits (F.ulp F.F32 0.0, p2 ~149)
                        andalso sameBits (F.ulp F.F32 nzero, p2 ~149)
                        andalso sameBits (F.ulp F.F32 (p2 ~140), p2 ~149)
                        andalso sameBits (F.ulp F.F32 (p2 ~1074), p2 ~149)
                        andalso sameBits (F.ulp F.F64 (p2 ~1074), p2 ~1074)
                        andalso sameBits (F.ulp F.F64 (p2 ~1030), p2 ~1074)
                        andalso sameBits (F.ulp F.F16 65504.0, 32.0)
                        andalso sameBits (F.ulp F.F16 1.0E10, 32.0)
                        andalso sameBits (F.ulp F.F64 (F.maxFinite F.F64), p2 971)
                        andalso sameBits (F.ulp F.F32 Real.negInf, Real.posInf)
                        andalso Real.isNan (F.ulp F.F32 nan))
      in () end

  (* every power of two of binary64, from 2^-1074 to 2^1023, with its bit
     pattern written down from the exponent alone *)
  fun powers () =
      let
        val () = section "all 2,098 powers of two (failure counts)"
        val n = 2098
        fun shl1 k = Word32.<< (0w1, Word.fromInt k)
        (* patterns of 2^(i - 1074) *)
        fun pat64 i =
            if i < 32 then (0w0, shl1 i)
            else if i < 52 then (shl1 (i - 32), 0w0)
            else (Word32.<< (Word32.fromInt (i - 51), 0w20), 0w0)
        fun patNarrow (mantBits, bias) i =
            let val e = i - 1074
                val lowest = 1 - bias - mantBits
            in
              if e < lowest then 0w0    (* 2^(lowest - 1) ties to even: zero *)
              else if e < 1 - bias then shl1 (e - lowest)
              else if e > bias then Word32.<< (Word32.fromInt (2 * bias + 1), Word.fromInt mantBits)
              else Word32.<< (Word32.fromInt (e + bias), Word.fromInt mantBits)
            end
        val xs = Vector.tabulate (n, fn i => F.fromBits64 (pat64 i))
        fun x i = Vector.sub (xs, i)
        fun ulpOk (fmt, mantBits, bias) i =
            let val e = Int.min (Int.max (i - 1074, 1 - bias), bias)
            in F.toBits64 (F.ulp fmt (x i)) = pat64 (e - mantBits + 1074)
               andalso F.toBits64 (F.ulp fmt (~ (x i))) = pat64 (e - mantBits + 1074)
            end
        fun both (toBits, p, sign) i =
            toBits (x i) = p i andalso toBits (~ (x i)) = Word32.orb (p i, sign)
      in
        law "fromBits64 doubles from each to the next; toBits64 gives the pattern back"
            (n, fn i => F.toBits64 (x i) = pat64 i
                        andalso (i = 0 orelse Real.== (x i, x (i - 1) + x (i - 1))));
        law "toBits16" (n, both (F.toBits16, patNarrow (10, 15), 0wx8000));
        law "toBitsBf16" (n, both (F.toBitsBf16, patNarrow (7, 127), 0wx8000));
        law "toBits32" (n, both (F.toBits32, patNarrow (23, 127), 0wx80000000));
        law "ulp f16" (n, ulpOk (F.F16, 10, 15));
        law "ulp bf16" (n, ulpOk (F.BF16, 7, 127));
        law "ulp f32" (n, ulpOk (F.F32, 23, 127));
        law "ulp f64" (n, ulpOk (F.F64, 52, 1023))
      end

  fun bitsAndPrecision () =
      ( bitPatterns (); rounding (); limits (); stepEdges (); stepBetween ()
      ; powers () )

  fun run () =
      ( edgeTables ()
      ; narrowing ()
      ; nans ()
      ; bounds ()
      ; exhaustive16 (w16, F.fromBits16, F.toBits16, 0x7BFF, 0x7C00)
      ; exhaustive16 (wb16, F.fromBitsBf16, F.toBitsBf16, 0x7F7F, 0x7F80)
      ; seeded32 ()
      ; seeded64 ()
      ; bulk ()
      ; large ()
      ; bitsAndPrecision () )
end
