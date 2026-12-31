(* test_ext.sml -- every helper on every generator.

   ExtTests is applied once per generator (see test_matrix.sml). It checks
   each RANDOM and RANDOM_EXT helper three ways:
     - against a pinned value from seed 2024, produced by an independent
       implementation of the generators and helpers (Python integers), so a
       change in any seeded output fails here;
     - against a reference built in this file from the raw `next` outputs
       (`ref64`, `ref32`, `ref53`, `topBit` describe how the generator turns
       raw outputs into 64, 32, 53 and 1 uniform bits);
     - by its stated properties (bounds, exceptions, draws consumed).
   Reals are compared with Real.== against exact dyadic fractions, never
   printed, so the output is identical on both compilers. *)

functor ExtTests
  (structure R : RANDOM_EXT
   val name : string
   val ref64 : R.state -> Word64.word * R.state
   val ref32 : R.state -> Word64.word * R.state
   val ref53 : R.state -> Word64.word * R.state
   val topBit : Word.word
   (* `bytes` takes `byteUnit` bytes, low byte first, from each `refUnit` *)
   val byteUnit : int
   val refUnit : R.state -> Word64.word * R.state
   val pins :
     { real01 : string, bools : string, dice : int list, wide : int
     , shuffle : int list, word32 : string, below1000 : string
     , belowWide : string, belowBig : string, bytes9 : string
     , real01Open : string, sample4 : int list, choose : int
     , perm8 : int list }) =
struct
  structure W = Word64

  val twoTo53 = 9007199254740992.0
  val twoTo52 = twoTo53 / 2.0

  fun t s = name ^ " " ^ s
  fun check s b = Harness.check (t s) b

  (* n chained draws of f *)
  fun draws f n s0 =
    let
      fun loop (0, s, acc) = (List.rev acc, s)
        | loop (k, s, acc) =
            let val (v, s') = f s in loop (k - 1, s', v :: acc) end
    in
      loop (n, s0, [])
    end

  (* two states are the same if they continue identically *)
  fun same (a, b) = #1 (R.words 4 a) = #1 (R.words 4 b)

  fun raisesDomain f = (ignore (f ()); false) handle Domain => true | _ => false
  fun raisesEmpty f = (ignore (f ()); false) handle Empty => true | _ => false

  fun frac s = Real.fromLargeInt (valOf (LargeInt.fromString s)) / twoTo53
  fun dec w = W.fmt StringCvt.DEC w
  fun hexBytes v =
    String.concat
      (List.map (fn b => StringCvt.padLeft #"0" 2 (Word8.fmt StringCvt.HEX b))
                (Word8Vector.foldr (op ::) [] v))
  fun leBytes w =
    List.tabulate (byteUnit, fn i =>
      Word8.fromInt (W.toInt (W.andb (W.>> (w, Word.fromInt (8 * i)), 0wxFF))))
  fun vlist v = Vector.foldr (op ::) [] v
  fun blist v = Word8Vector.foldr (op ::) [] v
  fun sorted xs =
    let
      fun ins (x : int, []) = [x]
        | ins (x, y :: ys) = if x <= y then x :: y :: ys else y :: ins (x, ys)
    in List.foldr ins [] xs end
  fun distinct xs =
    let val ys = sorted xs
        fun ok (a :: (r as b :: _)) = a <> b andalso ok r
          | ok _ = true
    in ok ys end
  fun iota n = List.tabulate (n, fn i => i)
  fun allReal p xs = List.all p xs

  fun run () =
    let
      val s0 = R.seed 0w2024

      (* ---------------- the original helpers ---------------- *)
      val _ = Harness.section (t "real01 / bool")
      val () = check "real01 pinned"
                 (Real.== (frac (#real01 pins), #1 (R.real01 s0)))
      val (rs, rEnd) = draws R.real01 500 s0
      val (ks, kEnd) = draws ref53 500 s0
      val () = check "real01 is 53 reference bits over 2^53"
                 (ListPair.allEq
                    (fn (r, k) =>
                       Real.== (r, Real.fromLargeInt (W.toLargeInt k) / twoTo53))
                    (rs, ks))
      val () = check "real01 consumes what the reference does" (same (rEnd, kEnd))
      val () = check "real01 in [0,1)"
                 (allReal (fn r => r >= 0.0 andalso r < 1.0) rs)
      val (bs, bEnd) = draws R.bool 64 s0
      val (ws, wEnd) = draws R.next 64 s0
      val () = Harness.checkString (t "bool pinned")
                 (#bools pins,
                  implode (List.map (fn b => if b then #"1" else #"0")
                                    (List.take (bs, 16))))
      val () = check "bool is the top bit of each output"
                 (bs = List.map (fn w => W.andb (W.>> (w, topBit), 0w1) = 0w1) ws
                  andalso same (bEnd, wEnd))

      val _ = Harness.section (t "intRange")
      val () = Harness.checkIntList (t "intRange (1,6) pinned")
                 (#dice pins, #1 (draws (R.intRange (1, 6)) 10 s0))
      val () = Harness.checkInt (t "intRange (~2000000000,2000000000) pinned")
                 (#wide pins, #1 (R.intRange (~2000000000, 2000000000) s0))
      val (wides, _) = draws (R.intRange (~2000000000, 2000000000)) 300 s0
      val () = check "wide range stays in bounds"
                 (List.all (fn i => i >= ~2000000000 andalso i <= 2000000000)
                           wides)
      val () = check "wide range reaches both signs"
                 (List.exists (fn i => i < 0) wides
                  andalso List.exists (fn i => i > 0) wides)
      val () = check "intRange lo > hi raises Domain"
                 (raisesDomain (fn () => R.intRange (5, 4) s0))
      val (one, oneS) = R.intRange (~7, ~7) s0
      val () = check "intRange lo = hi draws nothing"
                 (one = ~7 andalso same (oneS, s0))
      val () = check "intRange minInt..maxInt returns"
                 (case (Int.minInt, Int.maxInt) of
                      (SOME lo, SOME hi) => (ignore (R.intRange (lo, hi) s0); true)
                    | _ => true)
      val (sixes, _) = draws (R.intRange (1, 6)) 600 s0
      val () = check "intRange (1,6) hits all six faces"
                 (List.all (fn f => List.exists (fn x => x = f) sixes)
                           [1, 2, 3, 4, 5, 6]
                  andalso List.all (fn x => x >= 1 andalso x <= 6) sixes)

      val _ = Harness.section (t "words / shuffle")
      val () = check "words n is n calls of next"
                 (#1 (R.words 64 s0) = ws andalso same (#2 (R.words 64 s0), wEnd))
      val () = check "words 0 is empty and draws nothing"
                 (null (#1 (R.words 0 s0)) andalso same (#2 (R.words 0 s0), s0))
      val () = check "words ~1 raises Domain"
                 (raisesDomain (fn () => R.words ~1 s0))
      val () = Harness.checkIntList (t "shuffle 1..10 pinned")
                 (#shuffle pins, #1 (R.shuffle [1, 2, 3, 4, 5, 6, 7, 8, 9, 10] s0))
      val (sh, shEnd) = R.shuffle (iota 30) s0
      val () = Harness.checkIntList (t "shuffle is a permutation")
                 (iota 30, sorted sh)
      val () = check "shuffle of [] and [x] draws nothing"
                 (same (#2 (R.shuffle ([] : int list) s0), s0)
                  andalso #1 (R.shuffle [9] s0) = [9]
                  andalso same (#2 (R.shuffle [9] s0), s0))

      (* ---------------- word32 ---------------- *)
      val _ = Harness.section (t "word32")
      val () = Harness.checkString (t "word32 pinned")
                 (#word32 pins, Word32.fmt StringCvt.HEX (#1 (R.word32 s0)))
      val (w32s, w32End) = draws R.word32 200 s0
      val (r32s, r32End) = draws ref32 200 s0
      val () = check "word32 matches the reference high bits"
                 (List.map (fn w => W.fromLarge (Word32.toLarge w)) w32s = r32s
                  andalso same (w32End, r32End))
      val () = check "word32 sets the top bit about half the time"
                 (let val n = List.length
                                (List.filter
                                   (fn w => Word32.>= (w, 0wx80000000)) w32s)
                  in n > 60 andalso n < 140 end)

      (* ---------------- wordBelow ---------------- *)
      val _ = Harness.section (t "wordBelow")
      val () = Harness.checkString (t "wordBelow 1000 pinned")
                 (#below1000 pins, dec (#1 (R.wordBelow 0w1000 s0)))
      val () = Harness.checkString (t "wordBelow (2^40 + 7) pinned")
                 (#belowWide pins, dec (#1 (R.wordBelow 0wx10000000007 s0)))
      val big : W.word = 0wx8000000000000005
      val () = Harness.checkString (t "wordBelow (2^63 + 5) pinned")
                 (#belowBig pins, dec (#1 (R.wordBelow big s0)))
      val () = check "wordBelow 0 raises Domain"
                 (raisesDomain (fn () => R.wordBelow 0w0 s0))
      val (z, zS) = R.wordBelow 0w1 s0
      val () = check "wordBelow 1 is 0 and draws nothing"
                 (z = 0w0 andalso same (zS, s0))
      fun agrees k =
        let
          val (a, aEnd) = draws (R.intRange (0, k - 1)) 40 s0
          val (b, bEnd) = draws (R.wordBelow (W.fromInt k)) 40 s0
        in
          List.map W.fromInt a = b andalso same (aEnd, bEnd)
        end
      val () = check "wordBelow k = intRange (0, k-1), value and state"
                 (List.all agrees
                    [2, 3, 6, 7, 10, 255, 256, 257, 1000, 65536, 65537,
                     1000000, 1073741823, 2147483647])
      val () = check "wordBelow stays below a bound over 2^63"
                 (List.all (fn w => W.< (w, big))
                           (#1 (draws (R.wordBelow big) 200 s0)))
      val wideN : W.word = 0wx10000000000
      val (wideDraws, _) = draws (R.wordBelow wideN) 200 s0
      val () = check "wordBelow 2^40 in bounds and reaches past 2^32"
                 (List.all (fn w => W.< (w, wideN)) wideDraws
                  andalso List.exists (fn w => W.> (w, 0wxFFFFFFFF)) wideDraws)
      val (coins, _) = draws (R.wordBelow 0w2) 200 s0
      val () = check "wordBelow 2 gives only 0 and 1, both"
                 (List.all (fn w => w = 0w0 orelse w = 0w1) coins
                  andalso List.exists (fn w => w = 0w0) coins
                  andalso List.exists (fn w => w = 0w1) coins)
      val maxW : W.word = 0wxFFFFFFFFFFFFFFFF
      val () = check "wordBelow (2^64 - 1) never returns 2^64 - 1"
                 (List.all (fn w => w <> maxW)
                           (#1 (draws (R.wordBelow maxW) 50 s0)))

      (* ---------------- bytes ---------------- *)
      val _ = Harness.section (t "bytes")
      val () = Harness.checkString (t "bytes 9 pinned")
                 (#bytes9 pins, hexBytes (#1 (R.bytes 9 s0)))
      val () = Harness.checkIntList (t "bytes lengths")
                 ([0, 1, 3, 4, 5, 7, 8, 9, 16, 17, 100],
                  List.map (fn n => Word8Vector.length (#1 (R.bytes n s0)))
                           [0, 1, 3, 4, 5, 7, 8, 9, 16, 17, 100])
      val () = check "bytes 0 draws nothing" (same (#2 (R.bytes 0 s0), s0))
      val () = check "bytes ~1 raises Domain"
                 (raisesDomain (fn () => R.bytes ~1 s0))
      val u = byteUnit
      val (q1, sA) = refUnit s0
      val (q2, sB) = refUnit sA
      val (q3, sC) = refUnit sB
      val (b16, b16S) = R.bytes (2 * u) s0
      val () = check "bytes of two groups is two draws, little-endian, in order"
                 (blist b16 = leBytes q1 @ leBytes q2 andalso same (b16S, sB))
      val (b17, b17S) = R.bytes (2 * u + 1) s0
      val () = check "one byte more takes the low byte of a third draw"
                 (blist b17 = leBytes q1 @ leBytes q2 @ [hd (leBytes q3)]
                  andalso same (b17S, sC))
      val () = check "bytes 1 and bytes of one group consume one draw"
                 (same (#2 (R.bytes 1 s0), sA) andalso same (#2 (R.bytes u s0), sA))
      val () = check "bytes n is a prefix of bytes of two groups"
                 (List.all
                    (fn n => blist (#1 (R.bytes n s0)) = List.take (blist b16, n))
                    [0, 1, u - 1, u, u + 1, 2 * u - 1])
      val () = check "bytes a then bytes b is bytes (a + b) when a is whole groups"
                 (let val (x, xs) = R.bytes (3 * u) s0
                      val (y, _) = R.bytes 5 xs
                  in blist x @ blist y = blist (#1 (R.bytes (3 * u + 5) s0)) end)

      (* ---------------- real01Open / realRange ---------------- *)
      val _ = Harness.section (t "real01Open")
      val () = check "real01Open pinned"
                 (Real.== (frac (#real01Open pins), #1 (R.real01Open s0)))
      val (os, oEnd) = draws R.real01Open 2000 s0
      val (us, uEnd) = draws R.real01 2000 s0
      val () = check "real01Open strictly inside (0,1)"
                 (allReal (fn r => r > 0.0 andalso r < 1.0) os)
      val () = check "real01Open is (2 floor(u 2^52) + 1) / 2^53 of real01's u"
                 (ListPair.allEq
                    (fn (opn, u) =>
                       Real.== (opn, (Real.realFloor (u * twoTo52) * 2.0 + 1.0)
                                     / twoTo53))
                    (os, us)
                  andalso same (oEnd, uEnd))
      val () = check "real01Open is at least 2^-53 and at most 1 - 2^-53"
                 (allReal (fn r => r >= 1.0 / twoTo53
                                   andalso r <= 1.0 - 1.0 / twoTo53) os)

      val _ = Harness.section (t "realRange")
      val nan = 0.0 / 0.0
      val () = check "realRange lo > hi raises Domain"
                 (raisesDomain (fn () => R.realRange (1.0, 0.0) s0))
      val () = check "realRange NaN bound raises Domain"
                 (raisesDomain (fn () => R.realRange (nan, 1.0) s0)
                  andalso raisesDomain (fn () => R.realRange (0.0, nan) s0))
      val () = check "realRange infinite bound raises Domain"
                 (raisesDomain (fn () => R.realRange (0.0, Real.posInf) s0)
                  andalso raisesDomain (fn () => R.realRange (Real.negInf, 0.0) s0)
                  andalso raisesDomain
                            (fn () => R.realRange (Real.negInf, Real.posInf) s0))
      val (pt, ptS) = R.realRange (2.5, 2.5) s0
      val () = check "realRange (x, x) is x and draws nothing"
                 (Real.== (pt, 2.5) andalso same (ptS, s0))
      val (unit01, unitEnd) = draws (R.realRange (0.0, 1.0)) 200 s0
      val () = check "realRange (0, 1) is real01"
                 (ListPair.allEq Real.== (unit01, List.take (us, 200))
                  andalso same (unitEnd, #2 (draws R.real01 200 s0)))
      val (rr, _) = draws (R.realRange (~3.5, 7.25)) 1000 s0
      val () = check "realRange (~3.5, 7.25) in [lo, hi)"
                 (allReal (fn r => r >= ~3.5 andalso r < 7.25) rr)
      val () = check "realRange is lo + (hi - lo) * real01"
                 (ListPair.allEq (fn (r, u) => Real.== (r, ~3.5 + 10.75 * u))
                                 (rr, List.take (us, 1000)))
      val () = check "realRange covers both ends of the interval"
                 (List.exists (fn r => r < ~2.0) rr
                  andalso List.exists (fn r => r > 6.0) rr)
      val huge = Real.maxFinite
      val (hs, _) = draws (R.realRange (~huge, huge)) 200 s0
      val () = check "realRange over all finite reals does not overflow"
                 (allReal (fn r => Real.isFinite r andalso r >= ~huge
                                   andalso r <= huge) hs
                  andalso List.exists (fn r => r < 0.0) hs
                  andalso List.exists (fn r => r > 0.0) hs)
      val up = 1.0 + 2.0 / twoTo53
      val () = check "realRange between adjacent reals stays in [lo, hi]"
                 (allReal (fn r => r >= 1.0 andalso r <= up)
                          (#1 (draws (R.realRange (1.0, up)) 100 s0)))

      (* ---------------- choose / sample ---------------- *)
      val _ = Harness.section (t "choose")
      val v10 = Vector.tabulate (10, fn i => 100 + i)
      val () = Harness.checkInt (t "choose pinned") (#choose pins, #1 (R.choose v10 s0))
      val () = check "choose of an empty vector raises Empty"
                 (raisesEmpty (fn () => R.choose (Vector.fromList ([] : int list)) s0))
      val (only, onlyS) = R.choose (Vector.fromList ["x"]) s0
      val () = check "choose of one element draws nothing"
                 (only = "x" andalso same (onlyS, s0))
      val (cs, cEnd) = draws (R.choose v10) 300 s0
      val (is, iEnd) = draws (R.intRange (0, 9)) 300 s0
      val () = check "choose v is v[intRange (0, n-1)]"
                 (cs = List.map (fn i => 100 + i) is andalso same (cEnd, iEnd))
      val () = check "choose reaches every element"
                 (List.all (fn x => List.exists (fn c => c = x) cs) (vlist v10))

      val _ = Harness.section (t "sample")
      val v0to9 = Vector.tabulate (10, fn i => i)
      val () = Harness.checkIntList (t "sample 4 of 0..9 pinned")
                 (#sample4 pins, vlist (#1 (R.sample 4 v0to9 s0)))
      val () = check "sample k < 0 raises Domain"
                 (raisesDomain (fn () => R.sample ~1 v0to9 s0))
      val () = check "sample k > length raises Domain"
                 (raisesDomain (fn () => R.sample 11 v0to9 s0))
      val (none, noneS) = R.sample 0 v0to9 s0
      val () = check "sample 0 is empty and draws nothing"
                 (Vector.length none = 0 andalso same (noneS, s0))
      val () = check "sample 0 of an empty vector is empty"
                 (Vector.length (#1 (R.sample 0 (Vector.fromList ([] : int list)) s0))
                  = 0)
      val (all10, _) = R.sample 10 v0to9 s0
      val () = Harness.checkIntList (t "sample n of n is a permutation")
                 (iota 10, sorted (vlist all10))
      val () = check "sample k is the first k of sample n"
                 (List.all
                    (fn k => vlist (#1 (R.sample k v0to9 s0))
                             = List.take (vlist all10, k))
                    [1, 2, 5, 9])
      val v50 = Vector.tabulate (50, fn i => i * 3)
      val () = check "sample 7 of 50: distinct members, over 60 seeds"
                 (List.all
                    (fn i =>
                       let val xs = vlist (#1 (R.sample 7 v50
                                                 (R.seed (W.fromInt i))))
                       in List.length xs = 7 andalso distinct xs
                          andalso List.all
                                    (fn x => x mod 3 = 0 andalso x >= 0
                                             andalso x < 150) xs
                       end)
                    (iota 60))
      val (firsts, _) = draws (fn s => let val (v, s') = R.sample 1 v0to9 s
                                       in (Vector.sub (v, 0), s') end) 300 s0
      val () = check "sample 1 reaches every position"
                 (List.all (fn x => List.exists (fn c => c = x) firsts) (iota 10))

      (* ---------------- permutation / shuffleVector ---------------- *)
      val _ = Harness.section (t "permutation / shuffleVector")
      val () = Harness.checkIntList (t "permutation 8 pinned")
                 (#perm8 pins, vlist (#1 (R.permutation 8 s0)))
      val () = check "permutation ~1 raises Domain"
                 (raisesDomain (fn () => R.permutation ~1 s0))
      val () = check "permutation 0 and 1 draw nothing"
                 (Vector.length (#1 (R.permutation 0 s0)) = 0
                  andalso same (#2 (R.permutation 0 s0), s0)
                  andalso vlist (#1 (R.permutation 1 s0)) = [0]
                  andalso same (#2 (R.permutation 1 s0), s0))
      val (p50, p50S) = R.permutation 50 s0
      val () = Harness.checkIntList (t "permutation 50 sorted is 0..49")
                 (iota 50, sorted (vlist p50))
      val (sv, svS) = R.shuffleVector (Vector.fromList (iota 30)) s0
      val () = check "shuffleVector agrees with shuffle, order and state"
                 (vlist sv = sh andalso same (svS, shEnd))
      val () = check "permutation n is shuffleVector of 0..n-1"
                 (let val (q, qS) = R.shuffleVector (Vector.tabulate (50, fn i => i)) s0
                  in vlist q = vlist p50 andalso same (qS, p50S) end)
      val () = check "shuffleVector of an empty vector"
                 (Vector.length (#1 (R.shuffleVector (Vector.fromList ([] : string list)) s0))
                  = 0)
      val () = check "shuffleVector keeps duplicates"
                 (sorted (vlist (#1 (R.shuffleVector (Vector.fromList [5, 5, 1, 5, 1]) s0)))
                  = [1, 1, 5, 5, 5])
    in
      ()
    end
end
