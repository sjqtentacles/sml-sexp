(* demo.sml - parse a handful of representative s-expressions and pretty-print
   them back, showing fromString / fromStringMany / sexpEq. Deterministic:
   pure string parsing, no I/O beyond stdout. *)

fun unwrap (CharParsec.Ok v)  = v
  | unwrap (CharParsec.Err e) = raise Fail (CharParsec.errorToString e)

val () = print "sml-sexp demo\n"

val srcs =
  [ "(define (square x) (* x x))"
  , "'(1 2 3)"
  , "\"a string with \\\"quotes\\\"\""
  , "3.5"
  ]

val () =
  List.app
    (fn src =>
       let val v = unwrap (SexpParser.fromString src)
       in print ("  " ^ src ^ "\n    => " ^ SexpPretty.toString v ^ "\n") end)
    srcs

val () = print "\nfromStringMany \"1 2 3\":\n"
val many = unwrap (SexpParser.fromStringMany "1 2 3")
val () = print ("  ["
                ^ String.concatWith ", " (List.map SexpPretty.toString many)
                ^ "]\n")

val original = unwrap (SexpParser.fromString "(a (b c) 42)")
val reparsed = unwrap (SexpParser.fromString (SexpPretty.toString original))
val () = print ("\nsexpEq(original, reparsed pretty-print) = "
                ^ Bool.toString (sexpEq (original, reparsed)) ^ "\n")

val () = print "\ntoStringIndent 2 \"(a (b c) 42)\":\n"
val () = print (SexpPretty.toStringIndent 2 original ^ "\n")
