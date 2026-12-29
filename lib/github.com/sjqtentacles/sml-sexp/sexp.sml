(* sexp.sml
   S-expression datum codec for Standard ML.

   Provides:
     - `sexp` datatype (top-level)
     - `sexpEq : sexp * sexp -> bool` structural equality (handles Real)
     - `SexpParser` structure: fromString, fromStringMany
     - `SexpPretty` structure: toString, toStringIndent *)

(* ================================================================ datatype == *)

datatype sexp
  = Atom of string
  | Int  of IntInf.int
  | Real of real
  | Str  of string
  | List of sexp list
  | Quote        of sexp
  | Quasiquote   of sexp
  | Unquote      of sexp
  | UnquoteSplice of sexp

(* Structural equality.  `real` is not an SML equality type, so we cannot
   use `=` directly on `sexp` values that contain `Real`.  NaN equals NaN here
   and nothing else; `Real.compare` would raise on it. *)
fun realEq (a, b) = Real.== (a, b) orelse (Real.isNan a andalso Real.isNan b)

fun sexpEq (Atom s1,           Atom s2)           = s1 = s2
  | sexpEq (Int i1,            Int i2)            = i1 = i2
  | sexpEq (Real r1,           Real r2)           = realEq (r1, r2)
  | sexpEq (Str s1,            Str s2)            = s1 = s2
  | sexpEq (List xs1,          List xs2)          =
      ListPair.allEq sexpEq (xs1, xs2)
  | sexpEq (Quote x1,          Quote x2)          = sexpEq (x1, x2)
  | sexpEq (Quasiquote x1,     Quasiquote x2)     = sexpEq (x1, x2)
  | sexpEq (Unquote x1,        Unquote x2)        = sexpEq (x1, x2)
  | sexpEq (UnquoteSplice x1,  UnquoteSplice x2)  = sexpEq (x1, x2)
  | sexpEq _                                       = false

fun sexpListEq (xs, ys) = ListPair.allEq sexpEq (xs, ys)

(* ================================================================== parser == *)

structure SexpParser =
struct

infix 1 >>= >>
infix 1 <*
infix 4 <*> <$>
infixr 1 <|>
infix 0 <?>

open CharParsec

(* ---- character helpers ------------------------------------------------- *)

fun isDelim c =
  Char.isSpace c orelse
  c = #"(" orelse c = #")" orelse
  c = #"\"" orelse c = #";" orelse
  c = #"'" orelse c = #"`" orelse c = #","

fun hexDigitVal c =
  if Char.isDigit c       then Char.ord c - Char.ord #"0"
  else if c >= #"a" andalso c <= #"f"
       then Char.ord c - Char.ord #"a" + 10
  else       Char.ord c - Char.ord #"A" + 10

(* ---- token classification --------------------------------------------- *)

(* Normalise leading '-' to SML's '~' for Int/Real.fromString. *)
fun normSign s =
  if String.size s > 0 andalso String.sub (s, 0) = #"-"
  then "~" ^ String.extract (s, 1, NONE)
  else s

(* Is the whole token a number?  The Basis scanners read a numeric prefix and
   ignore the rest, so the token's shape is checked first:
     integer  sign? digit+
     real     sign? (digit+ [. digit*] | . digit+) ([eE] sign? digit+)?
   where a sign is -, + or SML's ~. *)
datatype shape = IntShape | RealShape | OtherShape

fun shapeOf s =
  let
    fun isSign c = c = #"-" orelse c = #"+" orelse c = #"~"
    fun dropSign cs = case cs of c :: rest => if isSign c then rest else cs | [] => []
    (* the number of leading digits, and what follows them *)
    fun digits cs =
      let fun go (n, c :: rest) = if Char.isDigit c then go (n + 1, rest) else (n, c :: rest)
            | go (n, [])        = (n, [])
      in go (0, cs) end
    fun exponent cs =
      case cs of
        [] => true
      | c :: rest =>
          (c = #"e" orelse c = #"E") andalso
          (case digits (dropSign rest) of (n, []) => n > 0 | _ => false)
    val (whole, rest) = digits (dropSign (explode s))
    val (fraction, tail) =
      case rest of #"." :: more => digits more | _ => (0, rest)
  in
    if whole + fraction = 0 then OtherShape
    else if List.null rest then IntShape
    else if exponent tail then RealShape
    else OtherShape
  end

(* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
   half the value of many decimals that round to a power of two, such as
   2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
   digits is not misread and is at most 1% low, which is enough to tell. Where
   Real.fromString is right this changes nothing. *)
fun realFromString s =
  case Real.fromString s of
    NONE => NONE
  | SOME r =>
      if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
      else
        let
          fun cut (_, []) = []
            | cut (n, c :: cs) =
                if c = #"e" orelse c = #"E" then c :: cs
                else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                then c :: cut (n, cs)
                else (if n < 3 then c else #"0") :: cut (n + 1, cs)
        in
          case Real.fromString (String.implode (cut (0, String.explode s))) of
            SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
          | NONE => SOME r
        end

(* The value of a RealShape token.  The Basis scanner stops at a point with no
   digit after it, so "1.e5" is read as "1.0e5".  An exponent of more than nine
   digits is settled here: the scanner may raise Overflow on one that does not
   fit an int, and any such number is infinite or zero. *)
fun realOf tok =
  let
    val (mantissa, rest) =
      Substring.splitl (fn c => c <> #"e" andalso c <> #"E") (Substring.full tok)
    val m = Substring.string mantissa
    val m = if String.isSuffix "." m then m ^ "0" else m
    val (sign, digits) =
      Substring.splitl (fn c => not (Char.isDigit c)) (Substring.triml 1 rest)
    val digits = Substring.string (Substring.dropl (fn c => c = #"0") digits)
    val negative = CharVector.exists (fn c => c = #"-" orelse c = #"~") (Substring.string sign)
  in
    if Substring.isEmpty rest then realFromString m
    else if String.size digits <= 9 then
      realFromString (m ^ "E" ^ (if negative then "~" else "")
                       ^ (if digits = "" then "0" else digits))
    else
      let
        val zero = negative
                   orelse CharVector.all (fn c => c = #"0" orelse not (Char.isDigit c)) m
        val v = if zero then 0.0 else Real.posInf
      in SOME (if String.isPrefix "~" m then ~v else v) end
  end

(* The R7RS names of the reals that are not finite. *)
fun nonFinite tok =
  case tok of
    "+inf.0" => SOME Real.posInf
  | "-inf.0" => SOME Real.negInf
  | "+nan.0" => SOME (Real.posInf - Real.posInf)
  | "-nan.0" => SOME (Real.posInf - Real.posInf)
  | _        => NONE

fun classifyTok raw =
  let val normed = normSign raw
  in
    case nonFinite raw of SOME r => Real r | NONE =>
    case shapeOf raw of
      IntShape =>
        (case IntInf.fromString normed of
           SOME i => Int i
         | NONE   => Atom raw)
    | RealShape =>
        (case realOf normed of
           SOME r => Real r
         | NONE   => Atom raw)
    | OtherShape => Atom raw
  end

(* ---- comment / whitespace --------------------------------------------- *)

(* Fail with [msg], without consuming, where p would succeed; otherwise go on
   with [next], whose own error messages are left as they are. *)
fun failIf p msg next =
  ((notFollowedBy p >> return false) <|> return true) >>= (fn found =>
    if found then fail msg else next)

(* A #|...|# block comment; these nest (SRFI 30). *)
fun blockComment () =
  string "#|" >>
  skipMany
    (   (sat (fn c => c <> #"#" andalso c <> #"|") >> return ())
    <|> delay blockComment
    <|> (notFollowedBy (string "|#") >> anyChar >> return ())
    ) >>
  string "|#" >> return ()

(* skipWS stops at an opener only when its comment never ends, so whatever
   comes after a skipWS is wrapped in this to say so. *)
fun unlessOpener next = failIf (string "#|") "unterminated block comment" next

(* Skip zero or more spaces, ; line comments, or #|...|# block comments.
   All alternatives must have type `unit parser` for <|> to typecheck. *)
fun skipWS () =
  skipMany
    (   (sat Char.isSpace >> return ())
    <|> (char #";" >> skipMany (sat (fn c => c <> #"\n")))
    <|> try (blockComment ())
    )

(* ---- mutually recursive parser group ---------------------------------- *)

(* All pXxx functions must be in one `fun ... and ...` block so they can
   reference each other without forward declarations. *)

(* \NNN three-digit decimal escape, after the backslash *)
fun decimalEscape () =
  digit >>= (fn d1 =>
  digit >>= (fn d2 =>
  digit >>= (fn d3 =>
    return ( (Char.ord d1 - Char.ord #"0") * 100
           + (Char.ord d2 - Char.ord #"0") * 10
           + (Char.ord d3 - Char.ord #"0") ))))

fun badEscape () =
  char #"\\" >> decimalEscape () >>= (fn n =>
    if n > 255 then return () else fail "")

fun strChar () =
  sat (fn c => c <> #"\"" andalso c <> #"\\")
  <|>
  (notFollowedBy (badEscape ()) >> char #"\\" >>
   choice
     [ char #"n"  >> return #"\n"
     , char #"t"  >> return #"\t"
     , char #"r"  >> return #"\r"
     , char #"\\" >> return #"\\"
     , char #"\"" >> return #"\""
     , char #"a"  >> return (Char.chr 7)
     , char #"b"  >> return #"\b"
     , char #"f"  >> return (Char.chr 12)
     , char #"v"  >> return (Char.chr 11)
     (* before \0, which is a prefix of it *)
     , try (decimalEscape () >>= (fn n => return (Char.chr n)))
     , char #"0"  >> return (Char.chr 0)
     (* \xHH hex escape (two hex digits) *)
     , try (char #"x" >>
            sat Char.isHexDigit >>= (fn h1 =>
            sat Char.isHexDigit >>= (fn h2 =>
              return (Char.chr (hexDigitVal h1 * 16 + hexDigitVal h2)))))
     , anyChar   (* catch-all: pass through as-is *)
     ])

and pStr () =
  char #"\"" >>
  many (strChar ()) >>= (fn chars =>
  failIf (badEscape ()) "escape out of range" (char #"\"" <?> "closing '\"'") >>
  return (Str (implode chars)))

(* An R7RS |quoted| symbol: any text, with \| \\ \" \a \b \t \n \r and \xH..;
   escapes.  Always an atom, whatever is between the bars. *)
and barHex () =
  char #"x" >> many1 (sat Char.isHexDigit) >>= (fn ds =>
  (char #";" <?> "';' after a \\x escape") >>
  let
    (* stops growing past the last character code *)
    val n = List.foldl (fn (d, n) => Int.min (256, n * 16 + hexDigitVal d)) 0 ds
  in if n > 255 then fail "escape out of range" else return (Char.chr n) end)

and barChar () =
  sat (fn c => c <> #"|" andalso c <> #"\\")
  <|>
  (char #"\\" >>
   (    delay barHex
    <|> (char #"|"  >> return #"|")
    <|> (char #"\\" >> return #"\\")
    <|> (char #"\"" >> return #"\"")
    <|> (char #"a"  >> return (Char.chr 7))
    <|> (char #"b"  >> return #"\b")
    <|> (char #"t"  >> return #"\t")
    <|> (char #"n"  >> return #"\n")
    <|> (char #"r"  >> return #"\r")
    <|> fail "unknown escape in a |symbol|" ))

and pBarAtom () =
  char #"|" >> many (barChar ()) >>= (fn chars =>
  (char #"|" <?> "closing '|'") >>
  failIf (sat (not o isDelim)) "expected a delimiter after a |symbol|"
         (return (Atom (implode chars))))

and pAtomOrNum () =
  many1 (sat (fn c => not (isDelim c))) >>= (fn chars =>
    return (classifyTok (implode chars)))

and pList () =
  char #"(" >> pItems () >>= (fn items =>
  unlessOpener (char #")" <?> "closing ')'") >>
  return (List items))

and pQuote () =
  char #"'" >> delay pSexp >>= (fn s => return (Quote s))

and pQuasiquote () =
  char #"`" >> delay pSexp >>= (fn s => return (Quasiquote s))

(* ",@" is one token (`string` does not consume a lone ","); a space keeps an
   atom that starts with @ apart, as in ", @x" *)
and pUnquoteSplice () =
  string ",@" >> delay pSexp >>= (fn s => return (UnquoteSplice s))

and pUnquote () =
  char #"," >> delay pSexp >>= (fn s => return (Unquote s))

(* Zero or more expressions with the blanks around them.  Blanks are skipped
   after each one, so that an iteration consumes nothing only where no
   expression starts; an error inside an expression is reported as it is. *)
and pItems () =
  skipWS () >>
  many (delay pDatum >>= (fn s => skipWS () >> return s))

and pSexp () = skipWS () >> pDatum ()

and pDatum () =
  unlessOpener (
  (* All alternatives are wrapped in `delay` so building the choice does not
     eagerly evaluate the sub-parsers (which would recurse back into pSexp). *)
  choice
    [ delay pList
    , delay pQuote
    , delay pQuasiquote
    , delay pUnquoteSplice
    , delay pUnquote
    , delay pStr
    , delay pBarAtom
    , delay pAtomOrNum
    ])

(* ---- public API ------------------------------------------------------- *)

(* Nothing but whitespace and comments up to the end of the input. *)
fun atEnd () = skipWS () >> unlessOpener eof

(* Parse exactly one s-expression, which must be the whole string. *)
fun fromString s =
  runParser (pSexp () <* atEnd ()) s

(* Parse zero or more s-expressions from the whole string. *)
fun fromStringMany s =
  runParser (pItems () <* atEnd ()) s

end (* SexpParser *)

(* ================================================================== pretty == *)

structure SexpPretty =
struct

(* Convert a leading SML-style tilde to minus for output. *)
fun fixSign s =
  if String.size s > 0 andalso String.sub (s, 0) = #"~"
  then "-" ^ String.extract (s, 1, NONE)
  else s

fun intToStr i = fixSign (IntInf.toString i)

(* Deterministic real formatting: Real.toString differs between MLton and
   Poly/ML (e.g. "30" vs "30.0"). Searches Real.fmt FIX(0), FIX(1), ... for
   the first fixed-decimal rendering that reparses to the same real
   (Real.fmt is byte-identical across both compilers).  Past 15 fixed digits
   it takes the shortest significant digits that reparse, written out in full
   down to 1e-7 and as `1.5e-20` below that. Always keeps a decimal point
   (matching this function's prior contract for otherwise-integral reals,
   which the parser round-trip relies on). *)
fun realToStr r =
  if Real.isNan r then "+nan.0"
  else if Real.== (r, Real.posInf) then "+inf.0"
  else if Real.== (r, Real.negInf) then "-inf.0"
  else
    let
      val neg = Real.signBit r
      val a = Real.abs r
      fun tryDigits n =
        if n > 15 then NONE
        else
          let val s = Real.fmt (StringCvt.FIX (SOME n)) a
          in case SexpParser.realFromString s of
                 SOME a' => if Real.== (a', a) then SOME s else tryDigits (n + 1)
               | NONE => tryDigits (n + 1)
          end
      (* the digits and exponent of the shortest SCI rendering that reparses *)
      fun shortest n =
        let
          val s = Real.fmt (StringCvt.SCI (SOME n)) a
          val same = case SexpParser.realFromString s of
                       SOME a' => Real.== (a', a)
                     | NONE => false
        in
          if n < 16 andalso not same then shortest (n + 1)
          else
            let val (mantissa, rest) = Substring.splitl (fn c => c <> #"E") (Substring.full s)
            in ( String.translate (fn #"." => "" | c => String.str c)
                                  (Substring.string mantissa)
               , valOf (Int.fromString (Substring.string (Substring.triml 1 rest))) )
            end
        end
      fun scientific () =
        let
          val (digits, e) = shortest 0
          val more = String.extract (digits, 1, NONE)
        in
          if e < 0 andalso e >= ~7 then
            "0." ^ CharVector.tabulate (~1 - e, fn _ => #"0") ^ digits
          else
            String.substring (digits, 0, 1) ^ (if more = "" then "" else "." ^ more)
            ^ (if e = 0 then "" else "e" ^ fixSign (Int.toString e))
        end
      val body =
        case tryDigits 0 of
            SOME s => s
          | NONE => scientific ()
      fun hasDecOrExp []        = false
        | hasDecOrExp (c :: cs) = c = #"." orelse c = #"e" orelse c = #"E"
                                   orelse hasDecOrExp cs
      val body' = if hasDecOrExp (explode body) then body else body ^ ".0"
    in if neg then "-" ^ body' else body' end

(* Escape a string so that SexpParser.fromString can read it back. *)
fun escapeStr s =
  let
    fun esc c =
      case c of
        #"\\"  => "\\\\"
      | #"\""  => "\\\""
      | #"\n"  => "\\n"
      | #"\t"  => "\\t"
      | #"\r"  => "\\r"
      | #"\^G" => "\\a"
      | #"\^H" => "\\b"
      | #"\^L" => "\\f"
      | #"\^K" => "\\v"
      | _ =>
          if Char.isPrint c then String.str c
          else
            let val n = Char.ord c
            in "\\" ^ (if n < 10 then "00" else if n < 100 then "0" else "")
                    ^ Int.toString n
            end
  in
    String.concat (List.map esc (explode s))
  end

(* An atom as it is where that reads back as the same atom, else |quoted|. *)
fun atomToStr s =
  let
    fun hex n = (if n < 16 then "" else hex (n div 16))
                ^ String.str (String.sub ("0123456789abcdef", n mod 16))
    fun esc c =
      case c of
        #"|"  => "\\|"
      | #"\\" => "\\\\"
      | _ => if Char.ord c < 32 orelse Char.ord c = 127
             then "\\x" ^ hex (Char.ord c) ^ ";"
             else String.str c
    val plain =
      s <> "" andalso not (CharVector.exists SexpParser.isDelim s)
      andalso not (String.isPrefix "|" s) andalso not (String.isPrefix "#|" s)
      andalso (case SexpParser.classifyTok s of Atom _ => true | _ => false)
  in
    if plain then s else "|" ^ String.translate esc s ^ "|"
  end

fun toString sexp =
  case sexp of
    Atom s          => atomToStr s
  | Int i           => intToStr i
  | Real r          => realToStr r
  | Str s           => "\"" ^ escapeStr s ^ "\""
  | List []         => "()"
  | List xs         => "(" ^ String.concatWith " " (List.map toString xs) ^ ")"
  | Quote x         => "'" ^ toString x
  | Quasiquote x    => "`" ^ toString x
  | Unquote x       =>
      (* ",@" would read as unquote-splicing *)
      let val s = toString x
      in (if String.isPrefix "@" s then ", " else ",") ^ s end
  | UnquoteSplice x => ",@" ^ toString x

(* Indented multi-line printer; `indent` spaces per nesting level (none if it
   is negative). *)
fun toStringIndent indent sexp =
  let
    val indent = Int.max (0, indent)
    fun pp depth s =
      case s of
        List [] => "()"
      | List xs =>
          let
            val pad   = String.implode (List.tabulate (depth * indent,       fn _ => #" "))
            val inner = String.implode (List.tabulate ((depth + 1) * indent, fn _ => #" "))
          in
            "(\n" ^
            String.concatWith "\n" (List.map (fn x => inner ^ pp (depth + 1) x) xs) ^
            "\n" ^ pad ^ ")"
          end
      | other => toString other
  in
    pp 0 sexp
  end

end (* SexpPretty *)
