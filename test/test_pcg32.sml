(* test_pcg32.sml -- the derived helpers on Pcg32, whose `next` yields only
   32 bits, plus the helpers' behaviour on a range of exactly 2^64. *)

structure Pcg32Tests =
struct
  structure P = Pcg32

  fun draws f n s0 =
    let
      fun loop (0, _, acc) = List.rev acc
        | loop (k, s, acc) =
            let val (v, s') = f s in loop (k - 1, s', v :: acc) end
    in
      loop (n, s0, [])
    end

  fun count p xs = List.length (List.filter p xs)

  fun run () =
    let
      val s0 = P.seed 0w42
      (* state after two raw outputs *)
      val (_, s2) = P.words 2 s0

      (* Expected values follow from the reference outputs A15C02B7 7B47F409
         joined as 0xA15C02B77B47F409. *)
      val _ = Harness.section "Pcg32 real01"
      val (r, r') = P.real01 s0
      val () = Harness.checkRealTol 1E~12 "first real01 from the joined word"
                 (5677329748551934.0 / 9007199254740992.0, r)
      val () = Harness.check "real01 advances two outputs"
                 (#1 (P.next r') = #1 (P.next s2))
      val rs = draws P.real01 10000 s0
      val () = Harness.check "real01 in [0,1)"
                 (List.all (fn x => x >= 0.0 andalso x < 1.0) rs)
      val low = count (fn x => x < 0.5) rs
      val () = Harness.check "real01 fills both halves"
                 (low > 4700 andalso low < 5300)
      val () = Harness.check "real01 mean near 1/2"
                 (Real.abs (List.foldl (op +) 0.0 rs / 10000.0 - 0.5) < 0.02)

      val _ = Harness.section "Pcg32 bool"
      val (b, b') = P.bool s0
      val () = Harness.checkBool "first bool is the top bit of the first output"
                 (true, b)
      val () = Harness.check "bool advances one output"
                 (#1 (P.next b') = 0wx7B47F409)
      val bs = draws P.bool 10000 s0
      val trues = count (fn b => b) bs
      val () = Harness.check "bool ~ balanced" (trues > 4700 andalso trues < 5300)

      (* A range of up to 2^32 values takes one output w per draw and gives
         lo + w mod span, after rejecting only the few top values of w that
         would bias it. 0xA15C02B7 = 2707161783. *)
      val _ = Harness.section "Pcg32 intRange"
      val (d, d') = P.intRange (1, 6) s0
      val () = Harness.checkInt "first intRange (1,6)" (4, d)
      val () = Harness.check "intRange (1,6) advances one output"
                 (#1 (P.next d') = 0wx7B47F409)
      val () = Harness.checkInt "first intRange (0,1000000)"
                 (159076, #1 (P.intRange (0, 1000000) s0))
      (* a span that does not divide 2^32 must not favour the low end: 43.2%
         of the range lies below ~205032705 (was 60.5%) *)
      val is = draws (P.intRange (~1500000000, 1500000000)) 10000 s0
      val () = Harness.check "wide range in bounds"
                 (List.all (fn i => i >= ~1500000000 andalso i <= 1500000000) is)
      val below = count (fn i => i < ~205032705) is
      val () = Harness.check "wide range unbiased" (below > 4020 andalso below < 4620)

      val _ = Harness.section "Pcg32 words / shuffle"
      val () = Support.checkWords "words stay the raw 32-bit outputs"
                 ([0wxA15C02B7, 0wx7B47F409, 0wxBA1D3330], #1 (P.words 3 s0))
      val () = Harness.check "words ~1 raises"
                 ((ignore (P.words ~1 s0); false)
                  handle Domain => true | _ => false)
      val input = List.tabulate (20, fn i => i)
      val (sh, _) = P.shuffle input s0
      val () = Harness.check "shuffle is a permutation"
                 (List.length sh = 20
                  andalso List.all (fn i => List.exists (fn j => i = j) sh) input)

      (* bytes: the outputs A15C02B7 7B47F409 BA1D3330 written little-endian
         in the order drawn, four bytes each, none discarded. *)
      val _ = Harness.section "Pcg32 bytes"
      fun hexOf v =
        String.concat
          (List.map (fn b => StringCvt.padLeft #"0" 2 (Word8.fmt StringCvt.HEX b))
                    (Word8Vector.foldr (op ::) [] v))
      val () = Harness.checkString "bytes 8 is two outputs in stream order"
                 ("B7025CA109F4477B", hexOf (#1 (P.bytes 8 s0)))
      val () = Harness.checkString "bytes 4 is the first output"
                 ("B7025CA1", hexOf (#1 (P.bytes 4 s0)))
      val () = Harness.check "bytes 1..4 consume one output, not two"
                 (List.all (fn n => #1 (P.next (#2 (P.bytes n s0))) = 0wx7B47F409)
                           [1, 2, 3, 4])
      val () = Harness.checkString "bytes 10 takes the low bytes of the third"
                 ("B7025CA109F4477B3033", hexOf (#1 (P.bytes 10 s0)))
      val () = Harness.check "bytes 5..8 consume two outputs, 9 three"
                 (List.all (fn n => #1 (P.next (#2 (P.bytes n s0))) = 0wxBA1D3330)
                           [5, 6, 7, 8]
                  andalso #1 (P.next (#2 (P.bytes 9 s0))) = 0wx83D2F293)

      (* With a 64-bit default int this range spans exactly 2^64 values and
         used to raise Div. *)
      val _ = Harness.section "intRange over every int"
      fun fullRange intRange =
        case (Int.minInt, Int.maxInt) of
            (SOME lo, SOME hi) => (ignore (intRange (lo, hi)); true)
          | _ => true
      val () = Harness.check "SplitMix64 minInt..maxInt"
                 (fullRange (fn r => SplitMix64.intRange r (SplitMix64.seed 0w0)))
      val () = Harness.check "Pcg32 minInt..maxInt"
                 (fullRange (fn r => P.intRange r s0))
    in
      ()
    end
end
