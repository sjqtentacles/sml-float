(* demo.sml - IEEE-754 <-> bytes codec: encode/decode round trips at all four
   widths, both byte orders, and the special values (+inf/-inf/NaN).
   Deterministic: identical output on every run and both compilers. *)

structure Fl = Float

fun fmtR n r =
  let val r = if Real.== (r, 0.0) then 0.0 else r
  in Real.fmt (StringCvt.FIX (SOME n)) r end

fun classify r =
  if Real.isNan r then "NaN"
  else if not (Real.isFinite r) then (if r > 0.0 then "+inf" else "-inf")
  else fmtR 6 r

val hexDigits = "0123456789abcdef"
fun byteHex b =
  String.str (String.sub (hexDigits, Word8.toInt b div 16))
  ^ String.str (String.sub (hexDigits, Word8.toInt b mod 16))
fun bytesToHex v =
  String.concatWith " " (List.map byteHex (Word8Vector.foldr (op ::) [] v))

val () = print "Float codec demo\n"

val pi = 3.14159265358979

val f32le = Fl.encodeF32Le pi
val () = print ("encodeF32Le pi          = " ^ bytesToHex f32le ^ "\n")
val () = print ("decodeF32Le round-trip  = " ^ fmtR 6 (Fl.decodeF32Le (f32le, 0)) ^ "\n")

val f64le = Fl.encodeF64Le pi
val () = print ("encodeF64Le/decode      = " ^ bytesToHex f64le ^ " -> "
                ^ fmtR 12 (Fl.decodeF64Le (f64le, 0)) ^ "\n")

val f16le = Fl.encodeF16Le 1.5
val () = print ("f16 round-trip of 1.5   = " ^ bytesToHex f16le ^ " -> "
                ^ fmtR 4 (Fl.decodeF16Le (f16le, 0)) ^ "\n")

val bf16le = Fl.encodeBf16Le pi
val () = print ("bf16 round-trip of pi   = " ^ bytesToHex bf16le ^ " -> "
                ^ fmtR 4 (Fl.decodeBf16Le (bf16le, 0)) ^ "\n")

val f32be = Fl.encodeF32Be pi
val () = print ("big-endian f32 of pi    = " ^ bytesToHex f32be ^ " -> "
                ^ fmtR 6 (Fl.decodeF32Be (f32be, 0)) ^ "\n")

val () = print ("+inf round-trip via f32 = " ^ classify (Fl.decodeF32Le (Fl.encodeF32Le (1.0 / 0.0), 0)) ^ "\n")
val () = print ("-inf round-trip via f32 = " ^ classify (Fl.decodeF32Le (Fl.encodeF32Le (~1.0 / 0.0), 0)) ^ "\n")
val () = print ("NaN  round-trip via f32 = " ^ classify (Fl.decodeF32Le (Fl.encodeF32Le (0.0 / 0.0), 0)) ^ "\n")

(* ---- format and byte order as values ---- *)

fun pad n s = StringCvt.padRight #" " n s
val formats = [Fl.F16, Fl.BF16, Fl.F32, Fl.F64]

val () = print "\nFormat as a value: 0.1 at each width (big-endian)\n"
val () =
  List.app (fn fmt =>
    let val b = Fl.encode (fmt, Fl.BE) 0.1
    in print (pad 5 (Fl.formatName fmt) ^ pad 24 (bytesToHex b) ^ "-> "
              ^ fmtR 9 (Fl.decode (fmt, Fl.BE) (b, 0))
              ^ "  exact: " ^ Bool.toString (Fl.fits fmt 0.1) ^ "\n")
    end) formats

(* ---- bulk: a whole buffer in one call ---- *)

val samples = Vector.fromList [0.0, 0.25, ~0.5, 1.0, 1.0 / 3.0]
val packed = Fl.encodeMany (Fl.F32, Fl.LE) samples
val unpacked = Fl.decodeMany (Fl.F32, Fl.LE) (Word8VectorSlice.full packed)
val () = print ("\nencodeMany f32 LE, 5 values = " ^ Int.toString (Word8Vector.length packed)
                ^ " bytes\n")
val () = print ("decodeMany                  = "
                ^ String.concatWith " " (List.map (fmtR 6) (Vector.foldr (op ::) [] unpacked))
                ^ "\n")
val () = print ("decodeOpt f64 at byte 16    = "
                ^ (case Fl.decodeOpt (Fl.F64, Fl.LE) (packed, 16) of
                     NONE => "NONE (only 4 bytes left)"
                   | SOME x => fmtR 6 x) ^ "\n")

(* ---- bit patterns and precision ---- *)

fun hex32 w = StringCvt.padLeft #"0" 8 (Word32.toString w)
val (hi, lo) = Fl.toBits64 0.1
val () = print ("\ntoBits32 1.0                = " ^ hex32 (Fl.toBits32 1.0) ^ "\n")
val () = print ("toBits64 0.1                = " ^ hex32 hi ^ " " ^ hex32 lo ^ "\n")
val () = print ("fromBits16 0x3E00           = " ^ fmtR 4 (Fl.fromBits16 0wx3E00) ^ "\n")
val () = print ("shortestFormat 1.5 / 100000.0 / 0.1 = "
                ^ String.concatWith " / "
                    (List.map (Fl.formatName o Fl.shortestFormat) [1.5, 100000.0, 0.1]) ^ "\n")
(* exponents rather than reals: ulp is a power of two *)
fun log2 x =
  let val e = #exp (Real.toManExp x) - 1
  in if e < 0 then "-" ^ Int.toString (~ e) else Int.toString e end
val () =
  List.app (fn fmt =>
    print (pad 5 (Fl.formatName fmt) ^ "ulp at 1.0 = 2^" ^ log2 (Fl.ulp fmt 1.0)
           ^ ", smallest subnormal = 2^" ^ log2 (Fl.minSubnormal fmt)
           ^ ", nextUp 1.0 - 1.0 = 2^" ^ log2 (Fl.nextUp fmt 1.0 - 1.0) ^ "\n"))
    formats
