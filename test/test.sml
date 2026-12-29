structure Tests =
struct
  open Harness
  open WasmAst

  (* ---------------------------------------------------------------- *)
  (* helpers                                                          *)
  (* ---------------------------------------------------------------- *)

  fun bytes (xs : int list) : Word8Vector.vector =
    Word8Vector.fromList (List.map Word8.fromInt xs)

  fun readBytes path =
    let val s = BinIO.openIn path
        val v = BinIO.inputAll s
    in BinIO.closeIn s; v end

  fun readText path =
    let val s = TextIO.openIn path
        val v = TextIO.inputAll s
    in TextIO.closeIn s; v end

  fun checkLarge name (expected, actual) =
    if expected = actual then check name true
    else (print ("    expected " ^ IntInf.toString expected
                 ^ " but got " ^ IntInf.toString actual ^ "\n");
          check name false)

  fun checkVals name (expected, actual) =
    if expected = actual then check name true
    else (print ("    expected " ^ valuesToString expected
                 ^ " but got " ^ valuesToString actual ^ "\n");
          check name false)

  (* equality-driven instruction-body check with readable failure *)
  fun checkInstrs name (expected : instr list, actual : instr list) =
    checkInt (name ^ " (len)") (length expected, length actual)
    before check name (expected = actual)

  (* A thunk must fail with the parser's *documented* Wat exception — not an
     uncaught Overflow/Option leaking from an unchecked Int.fromString/valOf.
     This is the cross-compiler determinism guarantee: on 32-bit-int MLton an
     unchecked conversion of an out-of-range literal raises Overflow, while on
     63-bit Poly/ML it would silently succeed. *)
  fun checkWatFails name thunk =
    let
      val outcome =
        (ignore (thunk ()); "returned")           (* no exception at all *)
        handle Wat.Wat _ => "wat"                  (* the documented failure *)
             | e => "other:" ^ exnName e           (* Overflow / Option / ... *)
    in
      if outcome = "wat" then check name true
      else (print ("    expected Wat failure, but got " ^ outcome ^ "\n");
            check name false)
    end

  (* ---------------------------------------------------------------- *)
  (* hand-built binary modules (inline byte vectors)                  *)
  (* ---------------------------------------------------------------- *)

  (* add (i32,i32)->i32 — same bytes as the committed add.wasm fixture *)
  val addModuleBytes = bytes
    [ 0x00,0x61,0x73,0x6D, 0x01,0x00,0x00,0x00,
      0x01,0x07,0x01,0x60,0x02,0x7F,0x7F,0x01,0x7F,
      0x03,0x02,0x01,0x00,
      0x07,0x07,0x01,0x03,0x61,0x64,0x64,0x00,0x00,
      0x0A,0x09,0x01,0x07,0x00,0x20,0x00,0x20,0x01,0x6A,0x0B ]

  (* sub (i32,i32)->i32 *)
  val subModuleBytes = bytes
    [ 0x00,0x61,0x73,0x6D, 0x01,0x00,0x00,0x00,
      0x01,0x07,0x01,0x60,0x02,0x7F,0x7F,0x01,0x7F,
      0x03,0x02,0x01,0x00,
      0x07,0x07,0x01,0x03,0x73,0x75,0x62,0x00,0x00,
      0x0A,0x09,0x01,0x07,0x00,0x20,0x00,0x20,0x01,0x6B,0x0B ]

  (* k ()->i64 returning the constant 4294967296 (= 2^32, needs 64 bits).
     i64.const is signed LEB128: 2^32 -> [0x80,0x80,0x80,0x80,0x10]. *)
  val i64ModuleBytes = bytes
    [ 0x00,0x61,0x73,0x6D, 0x01,0x00,0x00,0x00,
      0x01,0x05,0x01,0x60,0x00,0x01,0x7E,
      0x03,0x02,0x01,0x00,
      0x07,0x05,0x01,0x01,0x6B,0x00,0x00,
      0x0A,0x0A,0x01,0x08,0x00,0x42,0x80,0x80,0x80,0x80,0x10,0x0B ]

  (* ---------------------------------------------------------------- *)
  (* inline .wat covering the broader instruction set                 *)
  (* ---------------------------------------------------------------- *)

  val opsWat =
    "(module\n\
    \  (func (export \"sub\")  (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.sub)\n\
    \  (func (export \"divs\") (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.div_s)\n\
    \  (func (export \"rems\") (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.rem_s)\n\
    \  (func (export \"and\")  (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.and)\n\
    \  (func (export \"or\")   (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.or)\n\
    \  (func (export \"xor\")  (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.xor)\n\
    \  (func (export \"shl\")  (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.shl)\n\
    \  (func (export \"shrs\") (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.shr_s)\n\
    \  (func (export \"shru\") (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.shr_u)\n\
    \  (func (export \"i64shrs\") (param i64) (param i64) (result i64)\n\
    \     local.get 0 local.get 1 i64.shr_s)\n\
    \  (func (export \"lts\")  (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 i32.lt_s)\n\
    \  (func (export \"eqz\")  (param i32) (result i32)\n\
    \     local.get 0 i32.eqz)\n\
    \  (func (export \"sel\")  (param i32) (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 local.get 2 select)\n\
    \  (func (export \"drop2\") (param i32) (param i32) (result i32)\n\
    \     local.get 0 local.get 1 drop)\n\
    \  (func (export \"tee\")  (param i32) (result i32)\n\
    \     i32.const 7 local.tee 0 local.get 0 i32.add)\n\
    \  (func (export \"addwrap32\") (result i32)\n\
    \     i32.const 2147483647 i32.const 1 i32.add)\n\
    \  (func (export \"mulwrap32\") (result i32)\n\
    \     i32.const 65536 i32.const 65536 i32.mul)\n\
    \  (func (export \"addwrap64\") (result i64)\n\
    \     i64.const 9223372036854775807 i64.const 1 i64.add)\n\
    \  (func (export \"div64\") (param i64) (param i64) (result i64)\n\
    \     local.get 0 local.get 1 i64.div_s)\n\
    \  (global $g (mut i32) (i32.const 100))\n\
    \  (func (export \"gget\") (result i32) global.get $g)\n\
    \  (func (export \"gadd\") (param i32) (result i32)\n\
    \     global.get $g local.get 0 i32.add global.set $g global.get $g))\n"

  (* getg ()->i32 reading a mutable global initialized to 42 *)
  val globalModuleBytes = bytes
    [ 0x00,0x61,0x73,0x6D, 0x01,0x00,0x00,0x00,
      0x01,0x05,0x01,0x60,0x00,0x01,0x7F,
      0x03,0x02,0x01,0x00,
      0x06,0x06,0x01,0x7F,0x01,0x41,0x2A,0x0B,
      0x07,0x08,0x01,0x04,0x67,0x65,0x74,0x67,0x00,0x00,
      0x0A,0x06,0x01,0x04,0x00,0x23,0x00,0x0B ]

  (* ---------------------------------------------------------------- *)
  (* .wat snippets with an out-of-range *numeric index* literal,       *)
  (* templated on the literal so we can hit both a 30-digit monster    *)
  (* and a value one past i32.maxInt.  These reach every unchecked     *)
  (* Int.fromString/valOf on a parse path.  The parser must reject     *)
  (* them with its own Wat exception — never leak Overflow/Option.     *)
  (* ---------------------------------------------------------------- *)

  (* numeric global reference in a (global.get N) initializer -> gref   *)
  fun globalInitIdxWat n =
    "(module (global $g (mut i32) (i32.const 1))\n\
    \        (global (mut i32) (global.get " ^ n ^ ")))\n"

  (* numeric local index in a function body -> resolve/localRef         *)
  fun localIdxWat n =
    "(module (func (export \"f\") (result i32) local.get " ^ n ^ "))\n"

  (* numeric label index on a br -> labelRef                            *)
  fun labelIdxWat n =
    "(module (func (export \"f\")\n\
    \  block br " ^ n ^ " end))\n"

  (* numeric func index in a top-level (export ...) -> refTop           *)
  fun exportIdxWat n =
    "(module (func) (export \"f\" (func " ^ n ^ ")))\n"

  (* a value one past i32.maxInt (2^31), and a 30-digit monster *)
  val overI32 = "2147483648"
  val monster = "123456789012345678901234567890"

  (* ---------------------------------------------------------------- *)
  fun runAll () =
    let
      (* ============== LEB128 unsigned reference vectors ============== *)
      val () = section "leb128 unsigned (reference vectors)"
      val () = checkIntList "u 0"       ([0x00],           Leb128.encodeUList 0)
      val () = checkIntList "u 127"     ([0x7F],           Leb128.encodeUList 127)
      val () = checkIntList "u 128"     ([0x80,0x01],      Leb128.encodeUList 128)
      val () = checkIntList "u 300"     ([0xAC,0x02],      Leb128.encodeUList 300)
      val () = checkIntList "u 624485"  ([0xE5,0x8E,0x26], Leb128.encodeUList 624485)

      val () = section "leb128 signed (reference vectors)"
      val () = checkIntList "s 0"    ([0x00],      Leb128.encodeSList 0)
      val () = checkIntList "s -1"   ([0x7F],      Leb128.encodeSList (~1))
      val () = checkIntList "s 63"   ([0x3F],      Leb128.encodeSList 63)
      val () = checkIntList "s -64"  ([0x40],      Leb128.encodeSList (~64))
      val () = checkIntList "s 64"   ([0xC0,0x00], Leb128.encodeSList 64)
      val () = checkIntList "s 128"  ([0x80,0x01], Leb128.encodeSList 128)
      val () = checkIntList "s -128" ([0x80,0x7F], Leb128.encodeSList (~128))
      val () = checkIntList "s 2^32" ([0x80,0x80,0x80,0x80,0x10],
                                      Leb128.encodeSList 4294967296)

      (* ============== LEB128 round trips ============== *)
      val () = section "leb128 round trips"
      fun rtU n = let val (v, _) = Leb128.decodeU (Leb128.encodeU n, 0)
                  in checkLarge ("u rt " ^ IntInf.toString n) (n, v) end
      fun rtS n = let val (v, _) = Leb128.decodeS (Leb128.encodeS n, 0)
                  in checkLarge ("s rt " ^ IntInf.toString n) (n, v) end
      val () = List.app rtU [0,1,127,128,255,300,16384,624485,4294967296,
                             18446744073709551615]
      val () = List.app rtS [0,1,~1,63,64,~64,~65,127,~128,128,~129,
                             2147483647,~2147483648,4294967296,
                             ~9223372036854775808,9223372036854775807]

      val () = section "leb128 decode position advance"
      val () = let val (v, i) = Leb128.decodeU (bytes [0xE5,0x8E,0x26,0xFF], 0)
               in checkLarge "u value" (624485, v); checkInt "u nextIdx" (3, i) end
      val () = checkRaises "decodeU truncated raises"
                 (fn () => Leb128.decodeU (bytes [0x80,0x80], 0))

      (* ============== Decode: committed add.wasm fixture ============== *)
      val () = section "decode (committed add.wasm)"
      val fileBytes = readBytes "test/fixtures/add.wasm"
      val () = check "fixture bytes == inline bytes" (fileBytes = addModuleBytes)
      val m = Decode.decode fileBytes
      val () = checkInt "types count" (1, length (#types m))
      val () = checkInt "funcs count" (1, length (#funcs m))
      val () = checkInt "exports count" (1, length (#exports m))
      val () = checkInt "no imported funcs" (0, #numImportedFuncs m)
      val ft = hd (#types m)
      val () = check "add type params" (#params ft = [I32T, I32T])
      val () = check "add type results" (#results ft = [I32T])
      val f = hd (#funcs m)
      val () = checkInt "add typeIdx" (0, #typeIdx f)
      val () = check "add no locals" (null (#locals f))
      val () = checkInstrs "add body"
                 ([LocalGet 0, LocalGet 1, I32Add], #body f)
      val ex = hd (#exports m)
      val () = checkString "export name" ("add", #name ex)
      val () = check "export is func" (#kind ex = FuncExport)
      val () = checkInt "export index" (0, #index ex)

      (* ============== Decode + Interp: add / sub / i64 ============== *)
      val () = section "interp on decoded binary modules"
      val () = checkVals "add(5,7) = 12"
                 ([I32 12], Interp.run (m, "add", [I32 5, I32 7]))
      val () = checkVals "add(-1,1) = 0"
                 ([I32 0], Interp.run (m, "add", [I32 (~1), I32 1]))
      val msub = Decode.decode subModuleBytes
      val () = checkVals "sub(10,3) = 7"
                 ([I32 7], Interp.run (msub, "sub", [I32 10, I32 3]))
      val mk = Decode.decode i64ModuleBytes
      val () = checkVals "k() = i64 2^32"
                 ([I64 4294967296], Interp.run (mk, "k", []))
      val () = check "i64 result type" (#results (hd (#types mk)) = [I64T])

      (* ============== Decode error handling ============== *)
      val () = section "decode errors"
      val () = checkRaises "bad magic raises"
                 (fn () => Decode.decode (bytes [0x00,0x61,0x73,0x00,
                                                 0x01,0x00,0x00,0x00]))
      val () = checkRaises "truncated header raises"
                 (fn () => Decode.decode (bytes [0x00,0x61,0x73]))
      val () = checkRaises "bad version raises"
                 (fn () => Decode.decode (bytes [0x00,0x61,0x73,0x6D,
                                                 0x02,0x00,0x00,0x00]))

      (* ============== Wat: committed math.wat fixture ============== *)
      val () = section "wat (committed math.wat)"
      val watText = readText "test/fixtures/math.wat"
      val wm = Wat.parse watText
      val () = checkInt "wat funcs" (5, length (#funcs wm))
      val () = checkInt "wat exports" (5, length (#exports wm))
      val () = checkVals "wat add(3,4) = 7"
                 ([I32 7], Interp.run (wm, "add", [I32 3, I32 4]))
      val () = checkVals "wat fib(10) = 55"
                 ([I32 55], Interp.run (wm, "fib", [I32 10]))
      val () = checkVals "wat fib(0) = 0"
                 ([I32 0], Interp.run (wm, "fib", [I32 0]))
      val () = checkVals "wat fib(1) = 1"
                 ([I32 1], Interp.run (wm, "fib", [I32 1]))
      val () = checkVals "wat fact(5) = 120"
                 ([I32 120], Interp.run (wm, "fact", [I32 5]))
      val () = checkVals "wat fact(0) = 1"
                 ([I32 1], Interp.run (wm, "fact", [I32 0]))
      val () = checkVals "wat fibrec(10) = 55"
                 ([I32 55], Interp.run (wm, "fibrec", [I32 10]))
      val () = checkVals "wat fibrec(13) = 233"
                 ([I32 233], Interp.run (wm, "fibrec", [I32 13]))
      val () = checkVals "wat mul64(1e6,1e6) = 1e12"
                 ([I64 1000000000000],
                  Interp.run (wm, "mul64", [I64 1000000, I64 1000000]))

      (* ============== Round trip: binary add == text add ============== *)
      val () = section "binary/text equivalence"
      val () = checkVals "binary add == wat add on (5,7)"
                 (Interp.run (m, "add", [I32 5, I32 7]),
                  Interp.run (wm, "add", [I32 5, I32 7]))

      (* ============== Wat: broader instruction coverage ============== *)
      val () = section "wat (instruction coverage)"
      val om = Wat.parse opsWat
      fun r2 (name, a, b) = Interp.run (om, name, [I32 a, I32 b])
      val () = checkVals "sub(10,3)"   ([I32 7],   r2 ("sub", 10, 3))
      val () = checkVals "divs(20,3)"  ([I32 6],   r2 ("divs", 20, 3))
      val () = checkVals "divs(-20,3)" ([I32 (~6)],r2 ("divs", ~20, 3))
      val () = checkVals "rems(20,3)"  ([I32 2],   r2 ("rems", 20, 3))
      val () = checkVals "rems(-20,3)" ([I32 (~2)],r2 ("rems", ~20, 3))
      val () = checkVals "and(12,10)"  ([I32 8],   r2 ("and", 12, 10))
      val () = checkVals "or(12,10)"   ([I32 14],  r2 ("or", 12, 10))
      val () = checkVals "xor(12,10)"  ([I32 6],   r2 ("xor", 12, 10))
      val () = checkVals "shl(1,4)"    ([I32 16],  r2 ("shl", 1, 4))
      val () = checkVals "shrs(-16,2)" ([I32 (~4)],r2 ("shrs", ~16, 2))
      val () = checkVals "shru(-1,28)" ([I32 15],  r2 ("shru", ~1, 28))
      (* i64.shr_s of a large-magnitude negative must floor identically on both
         compilers. Operand's unsigned pattern 9223372036854775809 is the signed
         -(2^63-1); arithmetic >>1 = floor(-(2^63-1)/2) = -(2^62). Poly/ML 5.9.2's
         IntInf.~>> truncated here (giving -(2^62)+1); the interp now uses the
         floor-correct IntInf.div, so both compilers agree. *)
      val () = checkVals "i64.shr_s large-negative floors (cross-compiler)"
                 ([I64 (~4611686018427387904)],
                  Interp.run (om, "i64shrs", [I64 9223372036854775809, I64 1]))
      val () = checkVals "lts(3,5)=1"  ([I32 1],   r2 ("lts", 3, 5))
      val () = checkVals "lts(5,3)=0"  ([I32 0],   r2 ("lts", 5, 3))
      val () = checkVals "eqz(0)=1"
                 ([I32 1], Interp.run (om, "eqz", [I32 0]))
      val () = checkVals "eqz(9)=0"
                 ([I32 0], Interp.run (om, "eqz", [I32 9]))
      val () = checkVals "sel(11,22,1)=11"
                 ([I32 11], Interp.run (om, "sel", [I32 11, I32 22, I32 1]))
      val () = checkVals "sel(11,22,0)=22"
                 ([I32 22], Interp.run (om, "sel", [I32 11, I32 22, I32 0]))
      val () = checkVals "drop2(9,8)=9"  ([I32 9], r2 ("drop2", 9, 8))
      val () = checkVals "tee -> 14"
                 ([I32 14], Interp.run (om, "tee", [I32 0]))
      val () = checkVals "addwrap32 -> -2^31"
                 ([I32 (~2147483648)], Interp.run (om, "addwrap32", []))
      val () = checkVals "mulwrap32 -> 0"
                 ([I32 0], Interp.run (om, "mulwrap32", []))
      val () = checkVals "addwrap64 -> -2^63"
                 ([I64 (~9223372036854775808)],
                  Interp.run (om, "addwrap64", []))
      val () = checkVals "div64(1e12,1e6) = 1e6"
                 ([I64 1000000],
                  Interp.run (om, "div64", [I64 1000000000000, I64 1000000]))

      (* ============== Wat: out-of-range numeric literals ============== *)
      (* Untrusted digit strings past the i32 index range must produce the
         parser's documented Wat failure on BOTH compilers, never a leaked
         Overflow (MLton, 32-bit int) or a silent success (Poly/ML). *)
      val () = section "wat numeric-literal bounds"
      (* normal in-range indices still parse and run *)
      val () = checkVals "local.get 0 still parses"
                 ([I32 9],
                  Interp.run
                    (Wat.parse
                       "(module (func (export \"id\") (param i32) (result i32)\
                       \ local.get 0))",
                     "id", [I32 9]))
      val () = check "global.get 0 initializer still parses"
                 (length (#globals
                    (Wat.parse (globalInitIdxWat "0"))) = 2)
      (* global initializer numeric ref (line 304: valOf (Int.fromString)) *)
      val () = checkWatFails "global-init idx 2^31 rejected"
                 (fn () => Wat.parse (globalInitIdxWat overI32))
      val () = checkWatFails "global-init idx 30-digit rejected"
                 (fn () => Wat.parse (globalInitIdxWat monster))
      (* local index (line 181: resolve/Int.fromString) *)
      val () = checkWatFails "local idx 2^31 rejected"
                 (fn () => Wat.parse (localIdxWat overI32))
      val () = checkWatFails "local idx 30-digit rejected"
                 (fn () => Wat.parse (localIdxWat monster))
      (* label index (line 190: labelRef/Int.fromString) *)
      val () = checkWatFails "label idx 2^31 rejected"
                 (fn () => Wat.parse (labelIdxWat overI32))
      val () = checkWatFails "label idx 30-digit rejected"
                 (fn () => Wat.parse (labelIdxWat monster))
      (* top-level export index (line 342: refTop/Int.fromString) *)
      val () = checkWatFails "export idx 2^31 rejected"
                 (fn () => Wat.parse (exportIdxWat overI32))
      val () = checkWatFails "export idx 30-digit rejected"
                 (fn () => Wat.parse (exportIdxWat monster))

      (* ============== Globals (binary + text) ============== *)
      val () = section "globals"
      val gm = Decode.decode globalModuleBytes
      val () = checkInt "decoded globals count" (1, length (#globals gm))
      val () = checkVals "binary getg() = 42"
                 ([I32 42], Interp.run (gm, "getg", []))
      val () = checkVals "wat gget() = 100"
                 ([I32 100], Interp.run (om, "gget", []))
      val () = checkVals "wat gadd(5) = 105"
                 ([I32 105], Interp.run (om, "gadd", [I32 5]))

      (* ============== Interp trap handling ============== *)
      val () = section "interp traps"
      val () = checkRaises "div by zero traps"
                 (fn () => Interp.run (om, "divs", [I32 1, I32 0]))
      val () = checkRaises "unknown export traps"
                 (fn () => Interp.run (om, "nope", [I32 1, I32 0]))

      (* ============== Branches and the operand stack ============== *)
      val () = section "branch unwinding"
      fun runF body =
        Interp.run (Wat.parse ("(module (func (export \"f\") (result i32) " ^ body ^ "))"), "f", [])
      val () = checkVals "br out of block drops extra operands"
                 ([I32 17], runF "i32.const 10 block (result i32) i32.const 99 i32.const 7 br 0 end i32.add")
      val () = checkVals "br out of an empty-typed block"
                 ([I32 10], runF "i32.const 10 block i32.const 99 br 0 end")
      val () = checkVals "br through two blocks"
                 ([I32 17], runF "i32.const 10 block (result i32) i32.const 1 block i32.const 2 i32.const 7 br 1 end end i32.add")
      val () = checkVals "br out of if"
                 ([I32 17], runF "i32.const 10 i32.const 1 if (result i32) i32.const 99 i32.const 7 br 0 else i32.const 0 end i32.add")
      val () = checkVals "br to loop drops operands each time round"
                 ([I32 5], runF ("(local i32) i32.const 5 loop i32.const 99 local.get 0 i32.const 1 i32.add local.tee 0 "
                                 ^ "i32.const 3 i32.lt_s br_if 0 drop end"))
      val () = checkVals "br with two block results"
                 ([I32 3], runF "block (result i32 i32) i32.const 9 i32.const 1 i32.const 2 br 0 end i32.add")
      val () = checkVals "br from a block that consumed its parameter"
                 ([I32 4], runF "i32.const 4 i32.const 1 block (param i32) drop br 0 end")
      val () = checkVals "return ignores extra operands"
                 ([I32 7], runF "i32.const 1 i32.const 7 return")

      (* ============== Wat: numbers are whole tokens ============== *)
      val () = section "wat number tokens"
      fun const k = runF ("i32.const " ^ k)
      fun const64 k =
        Interp.run (Wat.parse ("(module (func (export \"f\") (result i64) i64.const " ^ k ^ "))"), "f", [])
      val () = checkVals "digit separators" ([I32 1000], const "1_000")
      val () = checkVals "hex with separator" ([I32 65535], const "0xff_FF")
      val () = checkVals "i32 lowest" ([I32 ~2147483648], const "-2147483648")
      val () = checkVals "i32 highest unsigned" ([I32 ~1], const "4294967295")
      val () = checkVals "i64 lowest" ([I64 ~9223372036854775808], const64 "-9223372036854775808")
      val () = checkVals "i64 highest unsigned" ([I64 ~1], const64 "18446744073709551615")
      val () = List.app
                 (fn k => checkWatFails ("i32.const " ^ k ^ " rejected") (fn () => const k))
                 ["12abc", "~5", "1__0", "_1", "1_", "0x", "0xg", "-", "--1",
                  "4294967296", "-2147483649"]
      val () = checkWatFails "i64.const 2^64 rejected" (fn () => const64 "18446744073709551616")
      val () = checkWatFails "i64.const -2^63-1 rejected" (fn () => const64 "-9223372036854775809")
      val () = checkVals "hex local index"
                 ([I32 20],
                  Interp.run
                    (Wat.parse
                       "(module (func (export \"f\") (param i32) (param i32) (result i32)\
                       \ local.get 0x1))",
                     "f", [I32 10, I32 20]))
      val () = checkWatFails "local index 0junk rejected" (fn () => Wat.parse (localIdxWat "0junk"))
      val () = checkWatFails "global initializer literal checked"
                 (fn () => Wat.parse "(module (global i32 (i32.const 4294967296)))")

      (* ============== Wat: string escapes ============== *)
      val () = section "wat string escapes"
      fun exportName lit =
        #name (hd (#exports (Wat.parse ("(module (func (export \"" ^ lit ^ "\")))"))))
      val () = checkString "hex pair" ("add", exportName "\\61dd")
      val () = checkString "simple escapes" ("\t\n\r\"'\\", exportName "\\t\\n\\r\\\"\\'\\\\")
      val () = checkString "\\u{41}" ("A", exportName "\\u{41}")
      val () = checkString "\\u{20AC}" ("\226\130\172", exportName "\\u{20AC}")
      val () = checkString "\\u{10FFFF}" ("\244\143\191\191", exportName "\\u{10FFFF}")
      val () = List.app
                 (fn e => checkWatFails (e ^ " rejected") (fn () => exportName e))
                 ["\\q", "\\6", "\\6g", "\\u41", "\\u{}", "\\u{41", "\\u{D800}", "\\u{110000}"]

      (* ============== Decode: widths, sizes, ordering ============== *)
      val () = section "decode strictness"
      val header = [0x00,0x61,0x73,0x6D, 0x01,0x00,0x00,0x00]
      fun decodeBody xs = Decode.decode (bytes (header @ xs))
      (* the documented exception, not a leaked Overflow *)
      fun checkDecodeFails name xs =
        check name ((ignore (decodeBody xs); false)
                    handle Decode.Decode _ => true | _ => false)
      fun checkDecodes name xs =
        check name ((ignore (decodeBody xs); true) handle _ => false)
      (* a single () -> () function with the given code-entry bytes *)
      fun oneFunc entry =
        [0x01,0x04,0x01,0x60,0x00,0x00, 0x03,0x02,0x01,0x00,
         0x0A, length entry + 2, 0x01, length entry] @ entry
      fun checkLebFails name thunk =
        check name ((ignore (thunk ()); false) handle Leb128.Leb128 _ => true | _ => false)
      val () = checkLarge "decodeUN 32 highest"
                 (4294967295, #1 (Leb128.decodeUN 32 (bytes [0xFF,0xFF,0xFF,0xFF,0x0F], 0)))
      val () = checkLarge "decodeUN allows zero padding"
                 (3, #1 (Leb128.decodeUN 32 (bytes [0x83,0x80,0x80,0x80,0x00], 0)))
      val () = checkLebFails "decodeUN 32 unused bits"
                 (fn () => Leb128.decodeUN 32 (bytes [0xFF,0xFF,0xFF,0xFF,0x1F], 0))
      val () = checkLebFails "decodeUN 32 six bytes"
                 (fn () => Leb128.decodeUN 32 (bytes [0x83,0x80,0x80,0x80,0x80,0x00], 0))
      val () = checkLebFails "decodeUN negative index"
                 (fn () => Leb128.decodeUN 32 (bytes [0x00], ~1))
      val () = checkLarge "decodeSN 32 lowest"
                 (~2147483648, #1 (Leb128.decodeSN 32 (bytes [0x80,0x80,0x80,0x80,0x78], 0)))
      val () = checkLebFails "decodeSN 32 bad sign extension"
                 (fn () => Leb128.decodeSN 32 (bytes [0x80,0x80,0x80,0x80,0x70], 0))
      val () = checkDecodeFails "section size 2^32-1" [0x00,0xFF,0xFF,0xFF,0xFF,0x0F]
      val () = checkDecodeFails "section size 2^31-1" [0x00,0xFF,0xFF,0xFF,0xFF,0x07]
      val () = checkDecodeFails "i64.const wider than 64 bits"
                 (oneFunc [0x00,0x42,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x01,0x1A,0x0B])
      val () = checkDecodes "table maximum 2^32-1"
                 [0x04,0x09,0x01,0x70,0x01,0x00,0xFF,0xFF,0xFF,0xFF,0x0F]
      val () = checkDecodes "custom section" [0x00,0x02,0x01,0x61]
      val () = checkDecodeFails "truncated custom section" [0x00,0x64]
      val () = checkDecodeFails "undersized section" [0x01,0x01,0x01,0x60,0x00,0x00,0x00]
      val () = checkDecodeFails "oversized section" [0x01,0x02,0x00,0x00]
      val () = checkDecodeFails "repeated section" [0x01,0x01,0x00,0x01,0x01,0x00]
      val () = checkDecodeFails "sections out of order" [0x03,0x01,0x00,0x01,0x01,0x00]
      val () = checkDecodes "data count between element and code"
                 [0x09,0x01,0x00,0x0C,0x01,0x00,0x0A,0x01,0x00,0x0B,0x01,0x00]
      val () = checkDecodes "one function" (oneFunc [0x00,0x0B])
      val () = checkDecodeFails "function body ended by else" (oneFunc [0x00,0x05])
      val () = checkDecodeFails "block ended by else" (oneFunc [0x00,0x02,0x40,0x05,0x0B])
      val () = checkDecodeFails "undersized function body"
                 [0x01,0x04,0x01,0x60,0x00,0x00, 0x03,0x02,0x01,0x00,
                  0x0A,0x04,0x01,0x01,0x00,0x0B]
      (* 50,000 = [0xD0,0x86,0x03] *)
      val () = checkDecodes "50000 locals" (oneFunc [0x01,0xD0,0x86,0x03,0x7F,0x0B])
      val () = checkDecodeFails "50001 locals" (oneFunc [0x01,0xD1,0x86,0x03,0x7F,0x0B])
      val () = checkDecodeFails "50001 locals over two runs"
                 (oneFunc [0x02,0xD0,0x86,0x03,0x7F,0x01,0x7E,0x0B])

      (* ============== Imported globals ============== *)
      val () = section "imported globals"
      (* imports one i32 global, defines a second as 42; "f" reads global k *)
      fun importedGlobal k =
        decodeBody
          [0x01,0x05,0x01,0x60,0x00,0x01,0x7F,
           0x02,0x08,0x01,0x01,0x6D,0x01,0x67,0x03,0x7F,0x00,
           0x03,0x02,0x01,0x00,
           0x06,0x06,0x01,0x7F,0x00,0x41,0x2A,0x0B,
           0x07,0x05,0x01,0x01,0x66,0x00,0x00,
           0x0A,0x06,0x01,0x04,0x00,0x23,k,0x0B]
      fun checkTrap name (reason, thunk) =
        checkString name
          (reason, (ignore (thunk ()); "returned") handle Interp.Trap s => s | e => exnName e)
      val () = checkVals "defined global follows the import"
                 ([I32 42], Interp.run (importedGlobal 1, "f", []))
      val () = checkTrap "imported global traps"
                 ("imported global unsupported", fn () => Interp.run (importedGlobal 0, "f", []))
      val () = checkTrap "past the last global"
                 ("global index out of range", fn () => Interp.run (importedGlobal 2, "f", []))

      (* ============== Start function and arguments ============== *)
      val () = section "start function"
      val startWat =
        "(module (global $g (mut i32) (i32.const 0))\n\
        \  (func $init i32.const 7 global.set $g)\n\
        \  (func (export \"get\") (result i32) global.get $g)\n\
        \  (start $init))\n"
      val () = checkVals "start runs before the export"
                 ([I32 7], Interp.run (Wat.parse startWat, "get", []))
      val () = checkTrap "a trap in start is reported"
                 ("unreachable",
                  fn () => Interp.run
                    (Wat.parse "(module (func $s unreachable) (func (export \"f\")) (start $s))", "f", []))

      val () = section "argument types"
      val () = checkTrap "i64 passed for i32"
                 ("argument type mismatch", fn () => Interp.run (om, "eqz", [I64 5]))
      val () = checkTrap "i32 passed for i64"
                 ("argument type mismatch", fn () => Interp.run (om, "div64", [I64 5, I32 1]))
      val () = checkVals "unsigned form of a negative i64 compares as negative"
                 ([I32 1],
                  Interp.run
                    (Wat.parse
                       "(module (func (export \"lt\") (param i64) (param i64) (result i32)\
                       \ local.get 0 local.get 1 i64.lt_s))",
                     "lt", [I64 9223372036854775809, I64 0]))

      (* ============== Malformed text and block labels ============== *)
      val () = section "wat rejects what it cannot read"
      val f = "(func $f (result i32) i32.const 1)"
      fun rejects name src = checkWatFails name (fn () => Wat.parse src)
      fun exportNames src = List.map #name (#exports (Wat.parse src))
      val () = rejects "extra item in an export" ("(module " ^ f ^ " (export \"f\" (func $f) junk))")
      val () = rejects "export without a target" ("(module " ^ f ^ " (export \"f\"))")
      val () = rejects "export without a name" ("(module " ^ f ^ " (export (func $f)))")
      val () = rejects "extra item in a start" "(module (func $f) (start $f $f))"
      val () = rejects "empty start" "(module (func $f) (start))"
      val () = rejects "two starts" "(module (func $f) (start $f) (start $f))"
      val () = rejects "misspelt field" "(module (fnuc))"
      val () = rejects "bare word in a module" "(module (func) junk)"
      val () = rejects "string in a module" "(module \"junk\")"
      val () = rejects "empty field" "(module ())"
      val () = rejects "second module" "(module) (module)"
      val () = rejects "bare word after the module" "(module) junk"
      val () = rejects "unterminated comment" "(module) (; open"
      val () = rejects "unterminated nested comment" "(module) (; (; ;)"
      val () = rejects "comment ending in ;" "(module) (; ;"
      val () = rejects "stray semicolon" "(module ; (func))"
      val () = rejects "two types for one named param" "(module (func (param $x i32 i64)))"
      val () = rejects "raw newline in a string" "(module (func (export \"a\nb\")))"
      val () = rejects "raw DEL in a string" "(module (func (export \"a\127b\")))"
      val () = checkStringList "module name, comments and ignored fields"
                 (["f"], exportNames
                   ("(; a (; b ;) ;) (module $m (type (func)) (memory 1) (table 1 funcref)\
                    \ (elem) (data) " ^ f ^ " (export \"f\" (func $f))) ;; end"))

      val () = checkStringList "tag and rec fields are ignored"
                 (["f"], exportNames
                   ("(module (rec (type $t (func))) (tag $e (param i32)) " ^ f
                    ^ " (export \"f\" (func $f)))"))
      val () = checkStringList "annotations are ignored"
                 (["f"], exportNames
                   ("(@a) (module (@custom \"x\" \"y\") " ^ f
                    ^ " (@b (c \"d\") e) (export \"f\" (func $f))) (@producers)"))
      val () = rejects "annotation without a name" ("(module (@ x) " ^ f ^ ")")
      val () = rejects "only an annotation" "(@module)"

      val () = section "labels after end and else"
      fun runBody body =
        Interp.run (Wat.parse ("(module (func (export \"f\") (result i32) " ^ body ^ "))"), "f", [])
      val () = checkVals "end of a block"
                 ([I32 1], runBody "block $a (result i32) i32.const 1 end $a")
      val () = checkVals "end of a loop"
                 ([I32 2], runBody "loop $a (result i32) i32.const 2 end $a")
      val () = checkVals "else and end of an if"
                 ([I32 4], runBody "i32.const 0 if $a (result i32) i32.const 3 else $a i32.const 4 end $a")
      val () = checkVals "end of an if without else"
                 ([I32 5], runBody "i32.const 1 if $a nop end $a i32.const 5")
      fun badLabel name body = checkWatFails name (fn () => runBody body)
      val () = badLabel "wrong label after end" "block $a (result i32) i32.const 1 end $b"
      val () = badLabel "outer label after inner end"
                 "block $a (result i32) block $b nop end $a i32.const 1 end $a"
      val () = badLabel "label after end of an unnamed block" "block (result i32) i32.const 1 end $a"
      val () = badLabel "wrong label after else"
                 "i32.const 0 if $a (result i32) i32.const 3 else $b i32.const 4 end"

      val () = section "leb128 signed, large negatives"
      val () = checkIntList "s -(2^63-1)"
                 ([0x81,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x80,0x7F],
                  Leb128.encodeSList (~9223372036854775807))
      val () = checkIntList "s -(2^63)-1"
                 ([0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0x7E],
                  Leb128.encodeSList (~9223372036854775809))
      val () = List.app
        rtS
        [~9223372036854775807, ~9223372036854775809, ~4611686018427387905,
         1 - IntInf.pow (2, 70), ~1 - IntInf.pow (2, 70)]
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
