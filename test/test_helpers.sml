(* test_helpers.sml -- real01 / intRange / bool / shuffle *)

structure HelperTests =
struct
  open Support

  structure R = SplitMix64

  fun run () =
    let
      val _ = Harness.section "real01 range"
      (* draw a batch; all in [0,1) *)
      fun drawReals (0, _, acc) = List.rev acc
        | drawReals (k, s, acc) =
            let val (r, s') = R.real01 s in drawReals (k-1, s', r::acc) end
      val reals = drawReals (1000, R.seed 0w12345, [])
      val () = Harness.check "real01 in [0,1)"
                 (List.all (fn r => r >= 0.0 andalso r < 1.0) reals)
      (* reproducible: pinned as exact fractions k / 2^53 (compared with
         Real.==), k from an independent implementation *)
      fun frac k = Real.fromLargeInt (valOf (LargeInt.fromString k))
                   / 9007199254740992.0
      val (r1, _) = R.real01 (R.seed 0w7)
      val () = Harness.check "real01 reproducible"
                 (Real.== (frac "3511274219185729", r1))
      (* 0.8833108082136426 and 0.6012629994179048 *)
      val () = Harness.check "real01 golden (SplitMix64 seed 0)"
                 (Real.== (frac "7956156453446585", #1 (R.real01 (R.seed 0w0))))
      val () = Harness.check "real01 golden (Xoshiro256ss seed 0)"
                 (Real.== (frac "5415695640260286",
                           #1 (Xoshiro256ss.real01 (Xoshiro256ss.seed 0w0))))

      val _ = Harness.section "intRange bounds"
      fun drawInts (lo, hi) (0, _, acc) = List.rev acc
        | drawInts (lo, hi) (k, s, acc) =
            let val (n, s') = R.intRange (lo, hi) s
            in drawInts (lo, hi) (k-1, s', n::acc) end
      val ns = drawInts (10, 20) (2000, R.seed 0w99, [])
      val () = Harness.check "intRange within [lo,hi]"
                 (List.all (fn n => n >= 10 andalso n <= 20) ns)
      (* hits both endpoints over enough draws *)
      val () = Harness.check "intRange hits lo" (List.exists (fn n => n = 10) ns)
      val () = Harness.check "intRange hits hi" (List.exists (fn n => n = 20) ns)
      (* reproducible: pinned *)
      val (i1, _) = R.intRange (0, 1000000) (R.seed 0w3)
      val () = Harness.checkInt "intRange reproducible" (806838, i1)
      val () = Harness.checkIntList "intRange (1,6) golden (seed 12345)"
                 ([3, 4, 4, 1, 4, 5, 3, 3, 2, 2],
                  drawInts (1, 6) (10, R.seed 0w12345, []))
      val () = Harness.checkInt "intRange (1,6) golden (Xoshiro256ss seed 0)"
                 (3, #1 (Xoshiro256ss.intRange (1, 6) (Xoshiro256ss.seed 0w0)))

      val _ = Harness.section "intRange edge cases"
      (* lo = hi -> single value, no modulo-by-zero *)
      val (single, _) = R.intRange (5, 5) (R.seed 0w0)
      val () = Harness.checkInt "intRange lo=hi" (5, single)
      (* negative ranges work *)
      val negs = drawInts (~5, 5) (500, R.seed 0w77, [])
      val () = Harness.check "intRange negative span within bounds"
                 (List.all (fn n => n >= ~5 andalso n <= 5) negs)
      (* lo > hi raises Domain *)
      val () = Harness.check "intRange lo>hi raises"
                 ((ignore (R.intRange (5, 4) (R.seed 0w0)); false)
                  handle Domain => true | _ => false)

      val _ = Harness.section "bool"
      fun drawBools (0, _, t, f) = (t, f)
        | drawBools (k, s, t, f) =
            let val (b, s') = R.bool s
            in drawBools (k-1, s', (if b then t+1 else t), (if b then f else f+1)) end
      val (trues, falses) = drawBools (10000, R.seed 0w555, 0, 0)
      val () = Harness.check "bool produces both values"
                 (trues > 0 andalso falses > 0)
      (* roughly balanced: within 10% of 50/50 over 10k draws (deterministic) *)
      val () = Harness.check "bool ~ balanced"
                 (Int.abs (trues - falses) < 1000)

      val _ = Harness.section "shuffle"
      val input = List.tabulate (20, fn i => i)
      val (shuffled, _) = R.shuffle input (R.seed 0w2024)
      (* same multiset (sorting both gives the original) *)
      fun insert (x, []) = [x]
        | insert (x, y::ys) = if x <= y then x::y::ys else y :: insert (x, ys)
      val sortedShuffle = List.foldr insert [] shuffled
      val () = Harness.checkIntList "shuffle is a permutation"
                 (input, sortedShuffle)
      (* reproducible for fixed seed: pinned *)
      val () = Harness.checkIntList "shuffle reproducible"
                 ([2, 18, 0, 13, 19, 6, 7, 3, 17, 5, 12, 14, 15, 16, 4, 10, 11,
                   9, 8, 1], shuffled)
      val () = Harness.checkIntList "shuffle 1..10 golden (seed 777)"
                 ([8, 6, 4, 2, 1, 7, 3, 9, 10, 5],
                  #1 (R.shuffle [1, 2, 3, 4, 5, 6, 7, 8, 9, 10] (R.seed 0w777)))
      (* empty and singleton are no-ops *)
      val (e, _) = R.shuffle ([] : int list) (R.seed 0w1)
      val () = Harness.checkIntList "shuffle empty" ([], e)
      val (sgl, _) = R.shuffle [42] (R.seed 0w1)
      val () = Harness.checkIntList "shuffle singleton" ([42], sgl)
    in
      ()
    end
end
