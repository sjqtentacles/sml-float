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
