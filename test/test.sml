(* Tests for sml-sexp: SexpParser and SexpPretty. *)

structure SexpTests =
struct
  open Harness

  (* ---- helpers ---- *)

  fun okVal (CharParsec.Ok v) = SOME v
    | okVal (CharParsec.Err _) = NONE

  fun isErr (CharParsec.Err _) = true
    | isErr (CharParsec.Ok _)  = false

  fun isOk r = not (isErr r)

  fun parse s     = SexpParser.fromString s
  fun parseMany s = SexpParser.fromStringMany s

  fun mustParse s =
    case SexpParser.fromString s of
      CharParsec.Ok v  => v
    | CharParsec.Err e => raise Fail ("parse failed: " ^ CharParsec.errorToString e)

  fun mustParseMany s =
    case SexpParser.fromStringMany s of
      CharParsec.Ok vs => vs
    | CharParsec.Err e => raise Fail ("parseMany failed: " ^ CharParsec.errorToString e)

  (* Check that a result matches a sexp using sexpEq. *)
  fun checkSexp name expected actual =
    check name (sexpEq (expected, actual))

  (* Round-trip helpers. *)
  fun roundtrip s =
    let val x = mustParse s
    in sexpEq (mustParse (SexpPretty.toString x), x) end

  fun roundtripMany s =
    let val xs  = mustParseMany s
        val s2  = String.concatWith " " (List.map SexpPretty.toString xs)
    in sexpListEq (mustParseMany s2, xs) end

  fun run () =
    let

      (* ============================================= *)
      val () = section "atom parsing"
      (* ============================================= *)

      val () = checkSexp "symbol atom" (Atom "foo") (mustParse "foo")
      val () = checkSexp "symbol with special chars"
                         (Atom "foo-bar?") (mustParse "foo-bar?")
      val () = checkSexp "plus-sign atom (not a number)" (Atom "+") (mustParse "+")
      val () = checkSexp "minus-sign atom (not a number)" (Atom "-") (mustParse "-")
      val () = checkSexp "star atom" (Atom "*") (mustParse "*")

      (* ============================================= *)
      val () = section "integer parsing"
      (* ============================================= *)

      val () = checkSexp "zero"     (Int 0)   (mustParse "0")
      val () = checkSexp "positive" (Int 42)  (mustParse "42")
      val () = checkSexp "negative" (Int ~42) (mustParse "-42")
      val () = checkSexp "large int"
        (Int (valOf (IntInf.fromString "123456789012345678901234567890")))
        (mustParse "123456789012345678901234567890")

      (* ============================================= *)
      val () = section "real parsing"
      (* ============================================= *)

      val () = checkSexp "simple float"   (Real 3.14)   (mustParse "3.14")
      val () = checkSexp "negative float" (Real ~1.5)   (mustParse "-1.5")
      val () = checkSexp "exponent"       (Real 1e10)   (mustParse "1e10")
      val () = checkSexp "dot-zero"       (Real 0.0)    (mustParse "0.0")
      val () = checkSexp "full exponent"  (Real 2500.0) (mustParse "2.5e3")

      (* ============================================= *)
      val () = section "string parsing"
      (* ============================================= *)

      val () = checkSexp "simple string"
        (Str "hello") (mustParse "\"hello\"")
      val () = checkSexp "string with newline escape"
        (Str "hello\nworld") (mustParse "\"hello\\nworld\"")
      val () = checkSexp "string with tab escape"
        (Str "a\tb") (mustParse "\"a\\tb\"")
      val () = checkSexp "string with backslash"
        (Str "a\\b") (mustParse "\"a\\\\b\"")
      val () = checkSexp "string with quote"
        (Str "say \"hi\"") (mustParse "\"say \\\"hi\\\"\"")
      val () = checkSexp "empty string"
        (Str "") (mustParse "\"\"")

      (* ============================================= *)
      val () = section "list parsing"
      (* ============================================= *)

      val () = checkSexp "empty list"  (List []) (mustParse "()")
      val () = checkSexp "singleton"   (List [Int 1]) (mustParse "(1)")
      val () = checkSexp "simple list"
        (List [Int 1, Int 2, Int 3]) (mustParse "(1 2 3)")
      val () = checkSexp "mixed list"
        (List [Atom "foo", Int 42, Str "bar"]) (mustParse "(foo 42 \"bar\")")
      val () = checkSexp "nested list depth 2"
        (List [List [Atom "a", Atom "b"],
               List [Atom "c", Atom "d"]])
        (mustParse "((a b) (c d))")

      (* depth-5 nested round-trip *)
      val depth5 = List [List [List [List [List [Atom "x", Atom "y"],
                                           Int 1],
                                     Str "z"],
                               Real 2.5],
                         Atom "top"]
      val () = checkBool "depth-5 round-trip" (true, roundtrip (SexpPretty.toString depth5))

      (* ============================================= *)
      val () = section "quote / quasiquote / unquote"
      (* ============================================= *)

      val () = checkSexp "quote atom"
        (Quote (Atom "foo")) (mustParse "'foo")
      val () = checkSexp "quote list"
        (Quote (List [Int 1, Int 2, Int 3])) (mustParse "'(1 2 3)")
      val () = checkBool "quote round-trip" (true, roundtrip "'(a b c)")

      val () = checkSexp "quasiquote atom"
        (Quasiquote (Atom "foo")) (mustParse "`foo")
      val () = checkSexp "quasiquote with unquote and splice"
        (Quasiquote (List [Atom "a",
                           Unquote (Atom "b"),
                           UnquoteSplice (Atom "c")]))
        (mustParse "`(a ,b ,@c)")

      val () = checkSexp "unquote"          (Unquote (Atom "x"))        (mustParse ",x")
      val () = checkSexp "unquote-splicing" (UnquoteSplice (Atom "xs")) (mustParse ",@xs")
      val () = checkBool "quasiquote round-trip" (true, roundtrip "`(a ,b ,@c)")

      (* ============================================= *)
      val () = section "comments"
      (* ============================================= *)

      val () = checkSexp "line comment before value" (Int 42)
        (mustParse "; this is a comment\n42")

      val () = checkBool "line comment between values"
        (true,
          case parseMany "1 ; comment\n2" of
            CharParsec.Ok [v1, v2] => sexpEq (v1, Int 1) andalso sexpEq (v2, Int 2)
          | _ => false)

      val () = checkBool "line comment at end of input"
        (true,
          case parseMany "foo ; trailing" of
            CharParsec.Ok [v] => sexpEq (v, Atom "foo")
          | _ => false)

      val () = checkSexp "block comment before value" (Int 42)
        (mustParse "#| block comment |# 42")

      val () = checkBool "block comment between values"
        (true,
          case parseMany "1 #| middle |# 2" of
            CharParsec.Ok [v1, v2] => sexpEq (v1, Int 1) andalso sexpEq (v2, Int 2)
          | _ => false)

      val () = checkSexp "block comment multi-line" (Atom "foo")
        (mustParse "#|\n  multi\n  line\n|#foo")

      (* ============================================= *)
      val () = section "fromStringMany"
      (* ============================================= *)

      val () = checkBool "parseMany empty"
        (true,
          case parseMany "" of
            CharParsec.Ok [] => true
          | _ => false)

      val () = checkBool "parseMany single"
        (true,
          case parseMany "42" of
            CharParsec.Ok [v] => sexpEq (v, Int 42)
          | _ => false)

      val () = checkBool "parseMany multiple"
        (true,
          case parseMany "(1 2) (3 4)" of
            CharParsec.Ok [v1, v2] =>
              sexpEq (v1, List [Int 1, Int 2]) andalso
              sexpEq (v2, List [Int 3, Int 4])
          | _ => false)

      val () = checkBool "parseMany with comments"
        (true,
          case parseMany "; skip\n1 2 ; skip\n3" of
            CharParsec.Ok [v1, v2, v3] =>
              sexpEq (v1, Int 1) andalso sexpEq (v2, Int 2) andalso sexpEq (v3, Int 3)
          | _ => false)

      (* ============================================= *)
      val () = section "error cases"
      (* ============================================= *)

      val () = checkBool "unclosed paren is error"
        (true, isErr (parseMany "(1 2"))
      val () = checkBool "extra close paren is error"
        (true, isErr (parseMany "1 2)"))
      val () = checkBool "unclosed string is error"
        (true, isErr (parse "\"unterminated"))

      (* ============================================= *)
      val () = section "pretty-printing"
      (* ============================================= *)

      val () = checkString "toString atom"      ("foo",    SexpPretty.toString (Atom "foo"))
      val () = checkString "toString int"       ("42",     SexpPretty.toString (Int 42))
      val () = checkString "toString neg int"   ("-1",     SexpPretty.toString (Int ~1))
      val () = checkString "toString empty list" ("()",    SexpPretty.toString (List []))
      val () = checkString "toString list"
        ("(1 2 3)", SexpPretty.toString (List [Int 1, Int 2, Int 3]))
      val () = checkString "toString quote"
        ("'foo",    SexpPretty.toString (Quote (Atom "foo")))
      val () = checkString "toString quasiquote"
        ("`foo",    SexpPretty.toString (Quasiquote (Atom "foo")))
      (* Literal expected strings, not a comparison against Real.toString --
         that function is exactly what realToStr avoids, since it disagrees
         between MLton and Poly/ML (e.g. "30" vs "30.0", "1E~3" vs "0.001"). *)
      val () = checkString "toString real small magnitude"
        ("0.001", SexpPretty.toString (Real 0.001))
      val () = checkString "toString real integral"
        ("3.0",   SexpPretty.toString (Real 3.0))
      val () = checkString "toString real negative"
        ("-1.5",  SexpPretty.toString (Real ~1.5))
      val () = checkString "toString unquote"
        (",x",      SexpPretty.toString (Unquote (Atom "x")))
      val () = checkString "toString unquote-splicing"
        (",@xs",    SexpPretty.toString (UnquoteSplice (Atom "xs")))
      val () = checkString "toString string with newline"
        ("\"a\\nb\"", SexpPretty.toString (Str "a\nb"))

      val () = checkBool "roundtrip integer"  (true, roundtrip "42")
      val () = checkBool "roundtrip neg int"  (true, roundtrip "-7")
      val () = checkBool "roundtrip float"    (true, roundtrip "3.14")
      val () = checkBool "roundtrip string"   (true, roundtrip "\"hello world\"")
      val () = checkBool "roundtrip nested"   (true, roundtrip "((a b) (c (d e)))")
      val () = checkBool "roundtrip many"     (true, roundtripMany "(a b) (c d) 42")

      (* toStringIndent round-trip *)
      val prog = List [Atom "define", Atom "x",
                       List [Atom "lambda", List [Atom "y"],
                             List [Atom "+", Atom "y", Int 1]]]
      val indented = SexpPretty.toStringIndent 2 prog
      val () = checkBool "toStringIndent round-trips"
        (true, sexpEq (mustParse indented, prog))

      (* ============================================= *)
      val () = section "sexp: properties (sml-check, seed 0wx1)"
      (* ============================================= *)
      val seed : Check.seed = 0wx1

      (* Small recursive s-expression generator, capped at depth 3, covering
         only Atom/Int/Str/List. Real/Quote/Quasiquote/Unquote/UnquoteSplice
         are deliberately skipped (avoids float-precision and read-macro
         edge cases). At depth 0 only leaves are emitted, guaranteeing
         termination. *)

      (* Atom: a short lowercase-letter string that always starts with a
         letter -- a token starting with a digit would be classified as an
         Int by the tokenizer, not an Atom. *)
      fun genAtom () : sexp Check.gen =
        Check.bind (Check.charRange (#"a", #"z")) (fn c0 =>
        Check.bind (Check.stringOf (Check.charRange (#"a", #"z"))) (fn tail =>
        Check.pure (Atom (String.str c0 ^ tail))))

      fun genInt () : sexp Check.gen =
        Check.map (Int o IntInf.fromInt) (Check.choose (~1000, 1000))

      fun genStr () : sexp Check.gen =
        Check.map Str (Check.stringOf Check.char)

      fun genLeaf () : sexp Check.gen =
        Check.oneof [genAtom (), genInt (), genStr ()]

      fun genSexp depth : sexp Check.gen =
        if depth <= 0 then genLeaf ()
        else
          Check.oneof
            [ genLeaf ()
            , Check.bind (Check.choose (0, 3)) (fn n =>
                Check.map List (Check.listOfLen n (genSexp (depth - 1))))
            ]

      val genSexpValue = genSexp 3

      val () =
        Harness.check "prop: parse (toString v) = SOME v (via sexpEq)"
          (case Check.quickCheck
                  (Check.forAll genSexpValue SexpPretty.toString
                     (fn v =>
                        case SexpParser.fromString (SexpPretty.toString v) of
                          CharParsec.Ok v' => sexpEq (v, v')
                        | CharParsec.Err _ => false)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

    in () end
end
