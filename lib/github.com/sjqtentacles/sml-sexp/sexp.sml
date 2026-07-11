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
   use `=` directly on `sexp` values that contain `Real`. *)
fun sexpEq (Atom s1,           Atom s2)           = s1 = s2
  | sexpEq (Int i1,            Int i2)            = i1 = i2
  | sexpEq (Real r1,           Real r2)           = Real.compare (r1, r2) = EQUAL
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

(* Does the token string look like a floating-point literal? *)
fun looksLikeFloat s =
  let
    val body =
      if String.size s > 0 andalso
         (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"~"
          orelse String.sub (s, 0) = #"+")
      then String.extract (s, 1, NONE)
      else s
    fun check []        = false
      | check (c :: cs) = c = #"." orelse c = #"e" orelse c = #"E"
                          orelse check cs
  in check (explode body) end

fun classifyTok raw =
  let val normed = normSign raw
  in
    if looksLikeFloat raw then
      case Real.fromString normed of
        SOME r => Real r
      | NONE   =>
          (case IntInf.fromString normed of
             SOME i => Int i
           | NONE   => Atom raw)
    else
      case IntInf.fromString normed of
        SOME i => Int i
      | NONE   => Atom raw
  end

(* ---- comment / whitespace --------------------------------------------- *)

(* Skip zero or more spaces, ; line comments, or #|...|# block comments.
   All alternatives must have type `unit parser` for <|> to typecheck. *)
fun skipWS () =
  skipMany
    (   (sat Char.isSpace >> return ())
    <|> (char #";" >> skipMany (sat (fn c => c <> #"\n")))
    <|> try (string "#|" >> manyTill anyChar (try (string "|#")) >> return ())
    )

(* ---- mutually recursive parser group ---------------------------------- *)

(* All pXxx functions must be in one `fun ... and ...` block so they can
   reference each other without forward declarations. *)

fun strChar () =
  (char #"\\" >>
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
     , char #"0"  >> return (Char.chr 0)
     (* \xHH hex escape (two hex digits) *)
     , try (char #"x" >>
            sat Char.isHexDigit >>= (fn h1 =>
            sat Char.isHexDigit >>= (fn h2 =>
              return (Char.chr (hexDigitVal h1 * 16 + hexDigitVal h2)))))
     (* \NNN three-digit decimal escape *)
     , try (digit >>= (fn d1 =>
            digit >>= (fn d2 =>
            digit >>= (fn d3 =>
              return (Char.chr ( (Char.ord d1 - Char.ord #"0") * 100
                               + (Char.ord d2 - Char.ord #"0") * 10
                               + (Char.ord d3 - Char.ord #"0") ))))))
     , anyChar   (* catch-all: pass through as-is *)
     ])
  <|> sat (fn c => c <> #"\"" andalso c <> #"\\")

and pStr () =
  char #"\"" >>
  many (strChar ()) >>= (fn chars =>
  (char #"\"" <?> "closing '\"'") >>
  return (Str (implode chars)))

and pAtomOrNum () =
  many1 (sat (fn c => not (isDelim c))) >>= (fn chars =>
    return (classifyTok (implode chars)))

and pList () =
  char #"(" >>
  (* `try (delay pSexp)` defers construction (avoiding infinite recursion) AND
     wraps each iteration in `try` so that if skipWS inside pSexp consumes the
     newline/indent before a closing ')' and then choice fails, the position is
     reset rather than propagating "consumed-then-failed" through `many`. *)
  many (try (delay pSexp)) >>= (fn items =>
  skipWS () >>
  (char #")" <?> "closing ')'") >>
  return (List items))

and pQuote () =
  char #"'" >> delay pSexp >>= (fn s => return (Quote s))

and pQuasiquote () =
  char #"`" >> delay pSexp >>= (fn s => return (Quasiquote s))

and pUnquoteSplice () =
  try (string ",@" >> delay pSexp >>= (fn s => return (UnquoteSplice s)))

and pUnquote () =
  char #"," >> delay pSexp >>= (fn s => return (Unquote s))

and pSexp () =
  skipWS () >>
  (* All alternatives are wrapped in `delay` so building the choice does not
     eagerly evaluate the sub-parsers (which would recurse back into pSexp). *)
  choice
    [ delay pList
    , delay pQuote
    , delay pQuasiquote
    , delay pUnquoteSplice
    , delay pUnquote
    , delay pStr
    , delay pAtomOrNum
    ]

(* ---- public API ------------------------------------------------------- *)

fun fromString s =
  runParser (skipWS () >> pSexp ()) s

(* Parse zero or more s-expressions from the whole string.
   `try` ensures that if pSexp consumes whitespace/comments then fails
   (e.g. a trailing line comment at EOF), many can stop cleanly. *)
fun fromStringMany s =
  runParser (many (try (pSexp ())) <* (skipWS () >> eof)) s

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
   (Real.fmt is byte-identical across both compilers); falls back to
   scientific notation past 15 fixed digits. Always keeps a decimal point
   (matching this function's prior contract for otherwise-integral reals,
   which the parser round-trip relies on). *)
fun realToStr r =
  if Real.isNan r then "nan"
  else if Real.== (r, Real.posInf) then "inf"
  else if Real.== (r, Real.negInf) then "-inf"
  else
    let
      val neg = r < 0.0
      val a = Real.abs r
      fun tryDigits n =
        if n > 15 then NONE
        else
          let val s = Real.fmt (StringCvt.FIX (SOME n)) a
          in case Real.fromString s of
                 SOME a' => if Real.== (a', a) then SOME s else tryDigits (n + 1)
               | NONE => tryDigits (n + 1)
          end
      val body =
        case tryDigits 0 of
            SOME s => s
          | NONE => fixSign (Real.fmt (StringCvt.SCI (SOME 16)) a)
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

fun toString sexp =
  case sexp of
    Atom s          => s
  | Int i           => intToStr i
  | Real r          => realToStr r
  | Str s           => "\"" ^ escapeStr s ^ "\""
  | List []         => "()"
  | List xs         => "(" ^ String.concatWith " " (List.map toString xs) ^ ")"
  | Quote x         => "'" ^ toString x
  | Quasiquote x    => "`" ^ toString x
  | Unquote x       => "," ^ toString x
  | UnquoteSplice x => ",@" ^ toString x

(* Indented multi-line printer; `indent` spaces per nesting level. *)
fun toStringIndent indent sexp =
  let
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
