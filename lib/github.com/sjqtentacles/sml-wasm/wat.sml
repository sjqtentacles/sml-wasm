(* wat.sml — WebAssembly text format (`.wat`) parser.

   A two-layer parser: a tokenizer (handling `;;` line comments, nested
   `(; ;)` block comments and `"..."` string literals) feeds an s-expression
   reader; the s-expressions are then interpreted as a module.  Functions use
   *linear* instruction syntax (explicit `block`/`loop`/`if`/`else`/`end`);
   folded instruction forms are rejected.  Identifiers (`$name`) for
   functions, globals, locals and block labels are resolved to indices. *)
structure Wat :> WAT =
struct
  open WasmAst
  exception Wat of string

  datatype tok  = LP | RP | ATOM of string | STR of string
  datatype sexp = A of string | S of string | L of sexp list

  val p32 = IntInf.<< (1, 0w32)  val p31 = IntInf.<< (1, 0w31)
  val p64 = IntInf.<< (1, 0w64)  val p63 = IntInf.<< (1, 0w63)
  fun toI32 n =
    let val m = IntInf.mod (n, p32) in Int32.fromLarge (if m >= p31 then m - p32 else m) end
  fun toI64 n =
    let val m = IntInf.mod (n, p64) in if m >= p63 then m - p64 else m end

  (* A whole token as an unsigned number: decimal or 0x hex digits, with `_`
     allowed between digits only.  NONE for anything else. *)
  fun scanNat str : IntInf.int option =
    let
      val hex = String.isPrefix "0x" str orelse String.isPrefix "0X" str
      val digits = if hex then String.extract (str, 2, NONE) else str
      val (base, isDigit) = if hex then (16 : IntInf.int, Char.isHexDigit)
                            else (10, Char.isDigit)
      fun value c =
        IntInf.fromInt (if Char.isDigit c then Char.ord c - Char.ord #"0"
                        else Char.ord (Char.toLower c) - Char.ord #"a" + 10)
      fun afterDigit ([], acc) = SOME acc
        | afterDigit (#"_" :: cs, acc) = needDigit (cs, acc)
        | afterDigit (cs, acc) = needDigit (cs, acc)
      and needDigit (c :: cs, acc) =
            if isDigit c then afterDigit (cs, acc * base + value c) else NONE
        | needDigit ([], _) = NONE
    in needDigit (String.explode digits, 0) end

  (* a constant for an N-bit type: from -2^(N-1) up to, not including, 2^N *)
  fun parseIntInf (str, minusMin, max) =
    let
      val (neg, s) = if String.isPrefix "-" str
                     then (true, String.extract (str, 1, NONE))
                     else if String.isPrefix "+" str
                       then (false, String.extract (str, 1, NONE))
                     else (false, str)
    in
      case scanNat s of
        NONE => raise Wat ("bad integer literal: " ^ str)
      | SOME v =>
          if (if neg then v > minusMin else v >= max)
          then raise Wat ("integer literal out of range: " ^ str)
          else if neg then ~v else v
    end
  fun parseI32 str = toI32 (parseIntInf (str, p31, p32))
  fun parseI64 str = toI64 (parseIntInf (str, p63, p64))

  (* Parse an untrusted numeric *index* literal (function/global/local/label
     or export target) with a CHECKED conversion.  Indices are held as `int`,
     but MLton's `int` is 32-bit (so a plain `Int.fromString` RAISES Overflow
     on values > 2^31-1) while Poly/ML's is a wider 63-bit int (so the same
     input silently succeeds) — divergent behaviour on both the parser
     contract and cross-compiler determinism.  We instead scan with
     `scanNat` (which never overflows) and bounds-check against a
     FIXED portable literal (2^31-1, the safe i32-index ceiling both
     compilers represent identically — never `Int.maxInt`, which is NONE on
     Poly/ML).  Only after that check does `IntInf.toInt` run, so it can
     never overflow.  Returns NONE on a bad or out-of-range literal, letting
     each call site raise its own `Wat` message. *)
  val indexMax : IntInf.int = 2147483647   (* 2^31 - 1 *)
  fun parseIndex str =
    case scanNat str of
      SOME n => if n <= indexMax
                then SOME (IntInf.toInt n) else NONE
    | NONE => NONE

  (* UTF-8 encoding of a Unicode scalar value *)
  fun utf8 code =
    let
      fun tail n = Char.chr (128 + n mod 64)
    in
      String.implode
        (if code < 0x80 then [Char.chr code]
         else if code < 0x800 then [Char.chr (0xC0 + code div 64), tail code]
         else if code < 0x10000 then
           [Char.chr (0xE0 + code div 4096), tail (code div 64), tail code]
         else
           [Char.chr (0xF0 + code div 262144), tail (code div 4096),
            tail (code div 64), tail code])
    end

  (* Decode the string escape whose character after the backslash is at [i];
     returns the index past it and the bytes it stands for. *)
  fun escape (s, i) =
    let
      val n = String.size s
      fun bad () = raise Wat "bad escape in string literal"
      fun hexByte () =
        if i + 1 < n andalso Char.isHexDigit (String.sub (s, i))
           andalso Char.isHexDigit (String.sub (s, i + 1))
        then case scanNat ("0x" ^ String.substring (s, i, 2)) of
               SOME b => (i + 2, String.str (Char.chr (IntInf.toInt b)))
             | NONE => bad ()
        else bad ()
      fun unicode () =
        let
          val rest = Substring.extract (s, i + 1, NONE)
          val (digits, close) = Substring.splitl (fn c => c <> #"}") rest
        in
          if Substring.isPrefix "{" rest andalso Substring.size close > 0 then
            case scanNat ("0x" ^ Substring.string (Substring.triml 1 digits)) of
              SOME c =>
                if c < 0xD800 orelse (c >= 0xE000 andalso c <= 0x10FFFF)
                then (i + 2 + Substring.size digits, utf8 (IntInf.toInt c))
                else bad ()
            | NONE => bad ()
          else bad ()
        end
    in
      case String.sub (s, i) of
        #"n" => (i + 1, "\n") | #"t" => (i + 1, "\t") | #"r" => (i + 1, "\r")
      | #"\"" => (i + 1, "\"") | #"'" => (i + 1, "'") | #"\\" => (i + 1, "\\")
      | #"u" => unicode ()
      | _ => hexByte ()
    end

  (* ---- tokenizer ---- *)
  fun tokenize s =
    let
      val n = String.size s
      fun isDelim c = c = #"(" orelse c = #")" orelse Char.isSpace c
      fun lp (i, acc) =
        if i >= n then List.rev acc
        else
          let val c = String.sub (s, i) in
            if Char.isSpace c then lp (i + 1, acc)
            else if c = #";" andalso i + 1 < n andalso String.sub (s, i + 1) = #";" then
              let fun skip j = if j >= n orelse String.sub (s, j) = #"\n"
                               then j else skip (j + 1)
              in lp (skip (i + 2), acc) end
            else if c = #"(" andalso i + 1 < n andalso String.sub (s, i + 1) = #";" then
              let fun skip (j, depth) =
                    if j + 1 >= n then raise Wat "unterminated block comment"
                    else if String.sub (s, j) = #"(" andalso String.sub (s, j + 1) = #";"
                      then skip (j + 2, depth + 1)
                    else if String.sub (s, j) = #";" andalso String.sub (s, j + 1) = #")"
                      then if depth = 1 then j + 2 else skip (j + 2, depth - 1)
                    else skip (j + 1, depth)
              in lp (skip (i + 2, 1), acc) end
            else if c = #"(" then lp (i + 1, LP :: acc)
            else if c = #")" then lp (i + 1, RP :: acc)
            else if c = #"\"" then
              let
                fun rd (j, cs) =
                  if j >= n then raise Wat "unterminated string literal"
                  else let val d = String.sub (s, j) in
                    if d = #"\"" then (j + 1, String.implode (List.rev cs))
                    else if d = #"\\" andalso j + 1 < n then
                      let val (next, text) = escape (s, j + 1)
                      in rd (next, List.revAppend (String.explode text, cs)) end
                    else if Char.ord d < 32 orelse Char.ord d = 127
                      then raise Wat "control character in string literal"
                    else rd (j + 1, d :: cs)
                  end
                val (j, str) = rd (i + 1, [])
              in lp (j, STR str :: acc) end
            else
              let
                fun rd j =
                  if j >= n orelse isDelim (String.sub (s, j))
                     orelse String.sub (s, j) = #";"
                  then j else rd (j + 1)
                val j = rd i
              in
                if j = i then raise Wat "stray ';'"
                else lp (j, ATOM (String.substring (s, i, j - i)) :: acc)
              end
          end
    in lp (0, []) end

  (* ---- s-expression reader ---- *)
  fun parseSexps tokens =
    let
      fun list (toks, acc) =
        case toks of
          [] => raise Wat "unexpected end of input (missing ')')"
        | RP :: rest => (List.rev acc, rest)
        | LP :: rest => let val (sub, rest') = list (rest, [])
                        in list (rest', L sub :: acc) end
        | ATOM a :: rest => list (rest, A a :: acc)
        | STR x :: rest  => list (rest, S x :: acc)
      fun top (toks, acc) =
        case toks of
          [] => List.rev acc
        | LP :: rest => let val (sub, rest') = list (rest, [])
                        in top (rest', L sub :: acc) end
        | RP :: _ => raise Wat "unexpected ')'"
        | ATOM a :: rest => top (rest, A a :: acc)
        | STR x :: rest  => top (rest, S x :: acc)
    in top (tokens, []) end

  fun parseValtype (A "i32") = I32T
    | parseValtype (A "i64") = I64T
    | parseValtype _ = raise Wat "unsupported value type (only i32/i64)"

  (* parse the items of a (param ...) / (local ...) into (name?, type) pairs *)
  fun parseNamedTypes items =
    case items of
      (A nm) :: rest =>
        if String.isPrefix "$" nm
        then (case rest of [t] => [(SOME nm, parseValtype t)]
                         | _ => raise Wat "a named param/local takes exactly one type")
        else List.map (fn it => (NONE, parseValtype it)) items
    | _ => List.map (fn it => (NONE, parseValtype it)) items

  (* split leading (param)/(result)/(local) decls from the instruction items *)
  fun gather (items, ps, rs, ls) =
    case items of
      (L (A "param" :: rest)) :: more  => gather (more, ps @ parseNamedTypes rest, rs, ls)
    | (L (A "result" :: rest)) :: more => gather (more, ps, rs @ List.map parseValtype rest, ls)
    | (L (A "local" :: rest)) :: more  => gather (more, ps, rs, ls @ parseNamedTypes rest)
    | _ => (ps, rs, ls, items)

  fun labelIndex (labels, name) =
    let fun go (_, []) = NONE
          | go (i, x :: xs) = if x = SOME name then SOME i else go (i + 1, xs)
    in go (0, labels) end

  fun simpleOp s =
    case s of
      "i32.add" => SOME I32Add | "i32.sub" => SOME I32Sub | "i32.mul" => SOME I32Mul
    | "i32.div_s" => SOME I32DivS | "i32.div_u" => SOME I32DivU
    | "i32.rem_s" => SOME I32RemS | "i32.rem_u" => SOME I32RemU
    | "i32.and" => SOME I32And | "i32.or" => SOME I32Or | "i32.xor" => SOME I32Xor
    | "i32.shl" => SOME I32Shl | "i32.shr_s" => SOME I32ShrS | "i32.shr_u" => SOME I32ShrU
    | "i32.rotl" => SOME I32Rotl | "i32.rotr" => SOME I32Rotr
    | "i32.eqz" => SOME I32Eqz | "i32.eq" => SOME I32Eq | "i32.ne" => SOME I32Ne
    | "i32.lt_s" => SOME I32LtS | "i32.lt_u" => SOME I32LtU
    | "i32.gt_s" => SOME I32GtS | "i32.gt_u" => SOME I32GtU
    | "i32.le_s" => SOME I32LeS | "i32.le_u" => SOME I32LeU
    | "i32.ge_s" => SOME I32GeS | "i32.ge_u" => SOME I32GeU
    | "i64.add" => SOME I64Add | "i64.sub" => SOME I64Sub | "i64.mul" => SOME I64Mul
    | "i64.div_s" => SOME I64DivS | "i64.div_u" => SOME I64DivU
    | "i64.rem_s" => SOME I64RemS | "i64.rem_u" => SOME I64RemU
    | "i64.and" => SOME I64And | "i64.or" => SOME I64Or | "i64.xor" => SOME I64Xor
    | "i64.shl" => SOME I64Shl | "i64.shr_s" => SOME I64ShrS | "i64.shr_u" => SOME I64ShrU
    | "i64.rotl" => SOME I64Rotl | "i64.rotr" => SOME I64Rotr
    | "i64.eqz" => SOME I64Eqz | "i64.eq" => SOME I64Eq | "i64.ne" => SOME I64Ne
    | "i64.lt_s" => SOME I64LtS | "i64.lt_u" => SOME I64LtU
    | "i64.gt_s" => SOME I64GtS | "i64.gt_u" => SOME I64GtU
    | "i64.le_s" => SOME I64LeS | "i64.le_u" => SOME I64LeU
    | "i64.ge_s" => SOME I64GeS | "i64.ge_u" => SOME I64GeU
    | _ => NONE

  (* parse a linear instruction stream into an instr list *)
  fun parseBody (items, localOf, funcOf, globalOf, blockType) =
    let
      val toks = ref items
      fun adv () = case !toks of x :: xs => (toks := xs; x)
                              | [] => raise Wat "unexpected end of function body"
      fun peekTok () = case !toks of x :: _ => SOME x | [] => NONE
      fun atomArg () = case adv () of A a => a
                                    | _ => raise Wat "expected an immediate operand"

      fun resolve (byName, what) name =
        if String.isPrefix "$" name then
          (case byName name of SOME i => i | NONE => raise Wat ("unknown " ^ what ^ ": " ^ name))
        else (case parseIndex name of SOME i => i
                                    | NONE => raise Wat ("bad " ^ what ^ " index"))
      val localRef  = resolve (localOf, "local")
      val funcRef   = resolve (funcOf, "function")
      val globalRef = resolve (globalOf, "global")
      fun labelRef (labels, name) =
        if String.isPrefix "$" name then
          (case labelIndex (labels, name) of SOME i => i
                                           | NONE => raise Wat ("unknown label: " ^ name))
        else (case parseIndex name of SOME i => i | NONE => raise Wat "bad label index")

      fun readLabel () =
        case peekTok () of
          SOME (A a) => if String.isPrefix "$" a then (ignore (adv ()); SOME a) else NONE
        | _ => NONE
      (* the optional label repeated after `end` or `else` *)
      fun closeLabel l =
        case readLabel () of
          NONE => ()
        | SOME a => if l = SOME a then ()
                    else raise Wat ("label does not match its block: " ^ a)
      fun readBlockType () =
        let
          fun decls (ps, rs) =
            case peekTok () of
              SOME (L (A "param" :: rest)) =>
                (ignore (adv ()); decls (ps @ List.map parseValtype rest, rs))
            | SOME (L (A "result" :: rest)) =>
                (ignore (adv ()); decls (ps, rs @ List.map parseValtype rest))
            | _ => (ps, rs)
        in
          case decls ([], []) of
            ([], []) => BTEmpty
          | ([], [t]) => BTVal t
          | sign => BTType (blockType sign)
        end

      fun seq labels =
        let
          fun loop acc =
            case peekTok () of
              NONE => (List.rev acc, "")
            | SOME (A "end")  => (ignore (adv ()); (List.rev acc, "end"))
            | SOME (A "else") => (ignore (adv ()); (List.rev acc, "else"))
            | SOME _ => loop (one labels :: acc)
        in loop [] end
      and one labels =
        case adv () of
          A kw => instrOf (kw, labels)
        | L _ => raise Wat "folded instructions are not supported (use linear form)"
        | S _ => raise Wat "unexpected string literal in instruction position"
      and instrOf (kw, labels) =
        case kw of
          "block" =>
            let val l = readLabel () val bt = readBlockType ()
                val (b, term) = seq (l :: labels)
            in if term = "end" then (closeLabel l; Block (bt, b))
               else raise Wat "expected 'end' for block" end
        | "loop" =>
            let val l = readLabel () val bt = readBlockType ()
                val (b, term) = seq (l :: labels)
            in if term = "end" then (closeLabel l; Loop (bt, b))
               else raise Wat "expected 'end' for loop" end
        | "if" =>
            let
              val l = readLabel () val bt = readBlockType ()
              val (thn, term) = seq (l :: labels)
              val () = closeLabel l
              val els =
                case term of
                  "else" => let val (e, t2) = seq (l :: labels)
                            in if t2 = "end" then (closeLabel l; e)
                               else raise Wat "expected 'end' after else" end
                | "end" => []
                | _ => raise Wat "expected 'else' or 'end' for if"
            in If (bt, thn, els) end
        | "br"     => Br   (labelRef (labels, atomArg ()))
        | "br_if"  => BrIf (labelRef (labels, atomArg ()))
        | "return" => Return
        | "call"   => Call (funcRef (atomArg ()))
        | "drop"   => Drop
        | "select" => Select
        | "nop"    => Nop
        | "unreachable" => Unreachable
        | "local.get"  => LocalGet  (localRef  (atomArg ()))
        | "local.set"  => LocalSet  (localRef  (atomArg ()))
        | "local.tee"  => LocalTee  (localRef  (atomArg ()))
        | "global.get" => GlobalGet (globalRef (atomArg ()))
        | "global.set" => GlobalSet (globalRef (atomArg ()))
        | "i32.const"  => I32Const (parseI32 (atomArg ()))
        | "i64.const"  => I64Const (parseI64 (atomArg ()))
        | _ => (case simpleOp kw of
                  SOME i => i
                | NONE => raise Wat ("unknown instruction: " ^ kw))

      val (body, term) = seq []
      val () = case term of "" => ()
                          | _ => raise Wat ("unmatched '" ^ term ^ "'")
    in body end

  fun parseFunc (rest0, myIdx, funcOf, globalOf, blockType) =
    let
      val rest1 = case rest0 of
                    (A nm) :: r => if String.isPrefix "$" nm then r else rest0
                  | _ => rest0
      fun grabExports (items, exps) =
        case items of
          (L (A "export" :: [S name])) :: more =>
            grabExports (more, { name = name, kind = FuncExport, index = myIdx } :: exps)
        | _ => (items, List.rev exps)
      val (rest2, inlExps) = grabExports (rest1, [])
      val (params, results, locals, bodyItems) = gather (rest2, [], [], [])
      val localEnv = params @ locals
      fun localOf name =
        let fun go (_, []) = NONE
              | go (i, (n, _) :: xs) = if n = SOME name then SOME i else go (i + 1, xs)
        in go (0, localEnv) end
      val body = parseBody (bodyItems, localOf, funcOf, globalOf, blockType)
      val ft  = { params = List.map #2 params, results = results }
      val fdef = { typeIdx = myIdx, locals = List.map #2 locals, body = body }
    in (ft, fdef, inlExps) end

  fun parseGlobal (rest0, gi, globalOf) =
    let
      val rest1 = case rest0 of
                    (A nm) :: r => if String.isPrefix "$" nm then r else rest0
                  | _ => rest0
      fun grabExports (items, exps) =
        case items of
          (L (A "export" :: [S name])) :: more =>
            grabExports (more, { name = name, kind = GlobalExport, index = gi } :: exps)
        | _ => (items, List.rev exps)
      val (rest2, inlExps) = grabExports (rest1, [])
      val (typ, mut, rest3) =
        case rest2 of
          (L [A "mut", t]) :: r => (parseValtype t, Var, r)
        | t :: r => (parseValtype t, Const, r)
        | [] => raise Wat "global is missing a type"
      fun gref g = if String.isPrefix "$" g
                   then (case globalOf g of SOME i => i | NONE => raise Wat ("unknown global: " ^ g))
                   else (case parseIndex g of SOME i => i | NONE => raise Wat "bad global index")
      val init =
        case rest3 of
          [L (A "i32.const" :: [A k])] => [I32Const (parseI32 k)]
        | [L (A "i64.const" :: [A k])] => [I64Const (parseI64 k)]
        | [L (A "global.get" :: [A g])] => [GlobalGet (gref g)]
        | _ => raise Wat "unsupported global initializer (expected a constant)"
    in ({ typ = typ, mut = mut, init = init }, inlExps) end

  (* an annotation, `(@name ...)`, which never changes a module's meaning *)
  fun isAnnotation (L (A kw :: _)) = String.isPrefix "@" kw andalso String.size kw > 1
    | isAnnotation _ = false

  fun parse src =
    let
      val fields =
        case List.filter (not o isAnnotation) (parseSexps (tokenize src)) of
          [L (A "module" :: fs)] =>
            (case fs of
               (A nm) :: rest => if String.isPrefix "$" nm then rest else fs
             | _ => fs)
        | (L (A "module" :: _)) :: _ => raise Wat "unexpected input after the module"
        | _ => raise Wat "expected a top-level (module ...)"

      fun nameOf rest =
        case rest of (A a) :: _ => if String.isPrefix "$" a then SOME a else NONE
                   | _ => NONE

      fun scan (items, fi, gi, fnames, gnames) =
        case items of
          [] => (List.rev fnames, List.rev gnames)
        | (L (A "func" :: rest)) :: more =>
            scan (more, fi + 1, gi, (fi, nameOf rest) :: fnames, gnames)
        | (L (A "global" :: rest)) :: more =>
            scan (more, fi, gi + 1, fnames, (gi, nameOf rest) :: gnames)
        | (L (A "import" :: _)) :: _ =>
            raise Wat "imports are not supported by the text parser"
        | _ :: more => scan (more, fi, gi, fnames, gnames)

      val (fnames, gnames) = scan (fields, 0, 0, [], [])
      fun funcOf name   = Option.map #1 (List.find (fn (_, n) => n = SOME name) fnames)
      fun globalOf name = Option.map #1 (List.find (fn (_, n) => n = SOME name) gnames)

      (* Block signatures with parameters or several results need a type entry
         of their own; these follow the one-per-function types. *)
      val blockTypes = ref ([] : functype list)
      fun blockType (ps, rs) =
        (blockTypes := { params = ps, results = rs } :: !blockTypes;
         length fnames + length (!blockTypes) - 1)

      fun refTop (byName, what) r =
        if String.isPrefix "$" r
        then (case byName r of SOME i => i | NONE => raise Wat ("unknown " ^ what ^ ": " ^ r))
        else (case parseIndex r of SOME i => i | NONE => raise Wat ("bad " ^ what ^ " index"))
      val funcTop = refTop (funcOf, "function")
      val globalTop = refTop (globalOf, "global")

      fun exportTarget (name, L [A "func", A r]) =
            { name = name, kind = FuncExport, index = funcTop r }
        | exportTarget (name, L [A "global", A r]) =
            { name = name, kind = GlobalExport, index = globalTop r }
        | exportTarget _ = raise Wat "unsupported export target"

      fun build (items, fi, gi, types, funcs, globs, exps, start) =
        case items of
          [] => { types = List.rev types @ List.rev (!blockTypes), funcs = List.rev funcs
                , globals = List.rev globs, exports = List.rev exps
                , start = start, numImportedFuncs = 0 }
        | (L (A "func" :: rest)) :: more =>
            let val (ft, fdef, inl) = parseFunc (rest, fi, funcOf, globalOf, blockType)
            in build (more, fi + 1, gi, ft :: types, fdef :: funcs, globs,
                      List.revAppend (inl, exps), start) end
        | (L (A "global" :: rest)) :: more =>
            let val (g, inl) = parseGlobal (rest, gi, globalOf)
            in build (more, fi, gi + 1, types, funcs, g :: globs,
                      List.revAppend (inl, exps), start) end
        | (L (A "export" :: [S name, target])) :: more =>
            build (more, fi, gi, types, funcs, globs, exportTarget (name, target) :: exps, start)
        | (L (A "start" :: [A r])) :: more =>
            if Option.isSome start then raise Wat "more than one start field"
            else build (more, fi, gi, types, funcs, globs, exps, SOME (funcTop r))
        | (field as L (A kw :: _)) :: more =>
            if isAnnotation field
               orelse List.exists (fn k => k = kw)
                        ["type", "rec", "memory", "table", "tag", "elem", "data"]
            then build (more, fi, gi, types, funcs, globs, exps, start)  (* ignored *)
            else if kw = "export" orelse kw = "start"
              then raise Wat ("malformed " ^ kw ^ " field")
            else raise Wat ("unsupported module field: " ^ kw)
        | _ => raise Wat "expected a module field"
    in
      build (fields, 0, 0, [], [], [], [], NONE)
    end
end
