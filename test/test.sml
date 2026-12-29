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

      (* ============================================= *)
      val () = section "tokens that only start like numbers"
      (* ============================================= *)

      fun checkAtom s = checkSexp ("atom " ^ s) (Atom s) (mustParse s)
      val () = List.app checkAtom
        [ "1+", "12abc", "1.2.3", "3e", "3e+", "0x1F", "1/2", "-", ".", "...", "-.", "+-5"
        , "1e5x", "e5", ".e5", "--1", "inf", "nan", "infinity" ]
      val () = checkSexp "1+ in a list" (List [Atom "1+", Atom "n"]) (mustParse "(1+ n)")
      val () = checkSexp "plus sign"      (Int 5)      (mustParse "+5")
      val () = checkSexp "tilde sign"     (Int ~5)     (mustParse "~5")
      val () = checkSexp "leading point"  (Real 0.5)   (mustParse ".5")
      val () = checkSexp "trailing point" (Real 3.0)   (mustParse "3.")
      val () = checkSexp "negative exponent" (Real ~0.025) (mustParse "-2.5e-2")
      val () = List.app
        (fn (s, r) => checkSexp ("reads " ^ s) (Real r) (mustParse s))
        [ ("1.e5", 1E5), ("1.E-2", 0.01), ("-1.e+2", ~100.0), (".5e3", 500.0), ("+.5E1", 5.0)
        , ("1e007", 1E7), ("1e0", 1.0), ("1e~2", 0.01), ("1e0000000000000000003", 1000.0)
        , ("1e99999999999999999999", Real.posInf), ("-1e99999999999999999999", Real.negInf)
        , ("1e-99999999999999999999", 0.0), ("0.0e99999999999999999999", 0.0)
        , ("1e999999999", Real.posInf), ("1e-999999999", 0.0) ]
      val () = checkSexp "upper-case exponent" (Real 2500.0) (mustParse "2.5E+3")

      (* ============================================= *)
      val () = section "decimal escapes"
      (* ============================================= *)

      fun errAt s =
        case parse s of
          CharParsec.Err e => (#line (#pos e), #col (#pos e), CharParsec.errorToString e)
        | CharParsec.Ok _  => (0, 0, "Ok")
      val () = checkSexp "\\065 is A" (Str "A") (mustParse "\"\\065\"")
      val () = checkSexp "\\000 is NUL" (Str "\000") (mustParse "\"\\000\"")
      val () = checkSexp "\\0 is NUL" (Str "\000") (mustParse "\"\\0\"")
      val () = checkSexp "\\0 before one digit" (Str "\0007") (mustParse "\"\\07\"")
      val () = checkSexp "\\255" (Str "\255") (mustParse "\"\\255\"")
      val () = checkString "\\256 is an error"
        ("parse error at line 1, column 3: escape out of range", #3 (errAt "\"a\\256\""))
      val () = checkString "\\999 is an error"
        ("parse error at line 1, column 2: escape out of range", #3 (errAt "\"\\999\""))
      val () = checkBool "\\999 inside a list is an error" (true, isErr (parse "(\"\\999\")"))
      val every = Str (CharVector.tabulate (256, Char.chr))
      val () = checkSexp "all 256 characters round-trip" every
        (mustParse (SexpPretty.toString every))

      (* ============================================= *)
      val () = section "equality of reals"
      (* ============================================= *)

      val nan = Real.posInf - Real.posInf
      val () = checkBool "NaN and 1.0" (false, sexpEq (Real nan, Real 1.0))
      val () = checkBool "1.0 and NaN" (false, sexpEq (Real 1.0, Real nan))
      val () = checkBool "NaN and NaN" (true, sexpEq (Real nan, Real nan))
      val () = checkBool "0.0 and -0.0" (true, sexpEq (Real 0.0, Real ~0.0))

      (* ============================================= *)
      val () = section "fromString takes the whole input"
      (* ============================================= *)

      val () = checkBool "two values" (true, isErr (parse "1 2"))
      val () = checkBool "extra close paren" (true, isErr (parse "(a))"))
      val () = checkBool "empty input" (true, isErr (parse ""))
      val () = checkString "the error names the end of input"
        ("parse error at line 1, column 3: expected end of input", #3 (errAt "1 2"))
      val () = checkString "an open list still asks for its close paren"
        ("parse error at line 1, column 5: expected closing ')'", #3 (errAt "(1 2"))
      val () = checkSexp "trailing space and comments" (Int 1)
        (mustParse " 1 #| x |# ; y\n ")

      (* ============================================= *)
      val () = section "nested and unterminated block comments"
      (* ============================================= *)

      val () = checkSexp "nested" (Int 42) (mustParse "#| a #| b |# c |# 42")
      val () = checkSexp "nested twice, no spaces" (Int 42)
        (mustParse "#|#|#||#|#|#42")
      val () = checkSexp "bars and hashes inside" (Int 42) (mustParse "#|| # | ## ||# 42")
      val () = checkSexp "comment before a close paren" (List [Atom "a"])
        (mustParse "(a #| b |# )")
      val () = checkSexp "a bar inside an atom" (Atom "a#|b") (mustParse "a#|b")
      val () = checkString "unterminated"
        ("parse error at line 1, column 3: unterminated block comment",
         case parseMany "1 #| oops" of
           CharParsec.Err e => CharParsec.errorToString e
         | CharParsec.Ok _  => "Ok")
      val () = checkString "unterminated before the value"
        ("parse error at line 1, column 1: unterminated block comment", #3 (errAt "#| oops"))
      val () = checkString "unterminated in a list"
        ("parse error at line 1, column 4: unterminated block comment", #3 (errAt "(a #| b)"))
      val () = checkBool "inner comment closed, outer not"
        (true, isErr (parseMany "#| a #| b |# 42"))

      (* ============================================= *)
      val () = section "printing reals"
      (* ============================================= *)

      fun checkReal' (r, s) =
        ( checkString ("prints " ^ s) (s, SexpPretty.toString (Real r))
        ; checkSexp ("reads " ^ s) (Real r) (mustParse s) )
      val () = List.app checkReal'
        [ (1.0 / 3.0, "0.3333333333333333"), (~1.0 / 3.0, "-0.3333333333333333")
        , (10.0 / 3.0, "3.3333333333333335"), (1E~20, "1e-20"), (~1.5E~20, "-1.5e-20")
        , (1.0 / 3.0E5, "0.0000033333333333333333"), (1.0 / 3.0E8, "3.3333333333333334e-9")
        , (0.1, "0.1"), (0.1 + 0.2, "0.30000000000000004") ]
      val () = checkString "negative zero" ("-0.0", SexpPretty.toString (Real ~0.0))
      val () = checkBool "negative zero reads back with its sign"
        (true, case mustParse "-0.0" of Real r => Real.signBit r | _ => false)

      (* ============================================= *)
      val () = section "reals that are not finite"
      (* ============================================= *)

      val () = List.app checkReal'
        [ (Real.posInf, "+inf.0"), (Real.negInf, "-inf.0"), (nan, "+nan.0") ]
      val () = checkSexp "reads -nan.0" (Real nan) (mustParse "-nan.0")
      val () = List.app checkAtom
        [ "inference", "infinite", "nanometer", "-inf", "inf.0", "+inf.05", "+inf.", "nan.0" ]

      (* ============================================= *)
      val () = section "atoms that need quoting"
      (* ============================================= *)

      fun checkPrint (x, s) =
        ( checkString ("prints " ^ s) (s, SexpPretty.toString x)
        ; checkBool ("reads back " ^ s) (true,
            case parse s of CharParsec.Ok y => sexpEq (x, y) | CharParsec.Err _ => false) )
      val () = List.app checkPrint
        [ (Atom "a b", "|a b|"), (Atom "42", "|42|"), (Atom "-1.5e3", "|-1.5e3|")
        , (Atom "", "||"), (Atom "+inf.0", "|+inf.0|"), (Atom "(", "|(|")
        , (Atom "'x", "|'x|"), (Atom ";c", "|;c|"), (Atom "|", "|\\||")
        , (Atom "#|", "|#\\||"), (Atom "a \\ b", "|a \\\\ b|"), (Atom "a\n\127", "|a\\xa;\\x7f;|")
        , (List [Atom "a b", Quote (Atom "")], "(|a b| '||)")
        , (Unquote (Atom "@x"), ", @x"), (Unquote (Atom "x@"), ",x@")
        , (UnquoteSplice (Atom "@x"), ",@@x") ]
      (* these are printed as they are *)
      val () = List.app (fn s => checkPrint (Atom s, s))
        [ "a|b", "a#|b", "a\\b", "1+", "...", "@x", "\206\187", "#t" ]
      val () = checkSexp "escapes between bars" (Atom "A|\\\"\a\b\t\n\r\255")
        (mustParse "|\\x41;\\|\\\\\\\"\\a\\b\\t\\n\\r\\x00FF;|")
      val () = checkSexp "a list of them" (List [Atom "a", Atom "1", List []])
        (mustParse "(|a| |1|())")
      val () = checkBool "every one-character atom round-trips" (true,
        List.all (fn i => let val a = Atom (String.str (Char.chr i))
                          in case parse (SexpPretty.toString a) of
                               CharParsec.Ok b => sexpEq (a, b) | _ => false end)
                 (List.tabulate (256, fn i => i)))
      val every = Atom (CharVector.tabulate (256, Char.chr))
      val () = checkBool "all 256 characters in one atom" (true,
        case parse (SexpPretty.toString every) of
          CharParsec.Ok b => sexpEq (every, b) | _ => false)

      (* ============================================= *)
      val () = section "error positions"
      (* ============================================= *)

      fun errMany s =
        case parseMany s of
          CharParsec.Err e => CharParsec.errorToString e
        | CharParsec.Ok _  => "Ok"
      fun checkErr (s, want) = checkString ("error in " ^ s) ("parse error at line " ^ want, errMany s)
      val () = List.app checkErr
        [ ("(1 2", "1, column 5: expected closing ')'")
        , ("1 (2\n (3 4)", "2, column 7: expected closing ')'")
        , ("(a \"x", "1, column 6: expected closing '\"'")
        , ("(a (b \"\\999\"))", "1, column 8: escape out of range")
        , ("1 2)", "1, column 4: expected end of input")
        , ("|a", "1, column 3: expected closing '|'")
        , ("|a|b", "1, column 4: expected a delimiter after a |symbol|")
        , ("|\\q|", "1, column 3: unknown escape in a |symbol|")
        , ("|\\x41|", "1, column 6: expected ';' after a \\x escape")
        , ("|\\x100;|", "1, column 8: escape out of range") ]
      val () = checkBool "a huge \\x escape is an error" (true,
        isErr (parse "|\\xffffffffffffffff41;|" handle Overflow => CharParsec.Ok (Int 0)))
      val () = checkBool ",@ alone is an error" (true, isErr (parseMany ",@"))
      val () = checkBool "(,@) is an error" (true, isErr (parse "(,@)"))
      val () = checkSexp ", @x is an unquoted atom" (Unquote (Atom "@x")) (mustParse ", @x")
      val () = checkSexp ",@ x splices" (UnquoteSplice (Atom "x")) (mustParse ",@ x")
      val () = checkInt "blanks and comments around values" (3,
        List.length (mustParseMany " 1 ; c\n (a #| b |# ) #| d |# 2 ; e"))

      val () = checkString "a negative indent is no indent"
        (SexpPretty.toStringIndent 0 (List [Atom "a", List [Atom "b"]]),
         SexpPretty.toStringIndent ~1 (List [Atom "a", List [Atom "b"]]) handle Size => "Size")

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

      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      val () = checkString "toString 2^63" ("9223372036854775808.0", SexpPretty.toString (Real (Math.pow (2.0, 63.0))))
      val () = check "reads 2.220446049250313e-16 exactly"
                 (case mustParse "2.220446049250313e-16" of
                      Real r => Real.== (r, Math.pow (2.0, ~52.0)) | _ => false)
    in () end
end
