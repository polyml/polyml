(* Converting a decimal value to a real must round to nearest.  When rounding
   up carried out of the mantissa the exponent was not incremented and the
   result was half the correct value.  Rounding the largest denormal up to the
   smallest normal number gave zero.  #341 *)

fun check true = () | check false = raise Fail "incorrect";

infix 4 ==;

local
    val op == = Real.==
    fun fromString s = valOf(Real.fromString s)
in
    val () = check(9007199254740991.5 == 9007199254740992.0);
    val () = check(fromString "9007199254740991.5" == 9007199254740992.0);
    val () = check(fromString "~9007199254740991.5" == ~9007199254740992.0);
    val () = check(fromString "9007199254740991.75" == 9007199254740992.0);
    val () = check(fromString "0.99999999999999999" == 1.0);
    (* Values that still fit are unchanged. *)
    val () = check(fromString "9007199254740991.0" == 9007199254740991.0);
    val () = check(fromString "9007199254740991.25" == 9007199254740991.0);
    (* Carrying from the largest denormal into the smallest normal number. *)
    val () = check(fromString "2.2250738585072012e~308" == Real.minNormalPos);
    (* Carrying out of the largest finite value gives infinity. *)
    val () = check(fromString "1.7976931348623158e308" == Real.maxFinite);
    val () = check(fromString "1.7976931348623159e308" == Real.posInf);
end;

local
    val op == = Real32.==
    fun fromString s = valOf(Real32.fromString s)
in
    val () = check((16777215.5 : Real32.real) == 16777216.0);
    val () = check(fromString "16777215.5" == 16777216.0);
    val () = check(fromString "~16777215.5" == ~16777216.0);
    val () = check(fromString "16777215.0" == 16777215.0);
    val () = check(fromString "1.1754943e~38" == Real32.minNormalPos);
    val () = check(fromString "3.4028235e38" == Real32.maxFinite);
    val () = check(fromString "3.4028236e38" == Real32.posInf);
end;
