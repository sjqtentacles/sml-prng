(* test_state.sml -- state export/import (toWords, fromWords), the xoshiro256
   jumps, and Pcg32 streams and skip-ahead.

   Reference values:
   - xoshiro256** from state (1, 2, 3, 4): 11520, 0, 1509978240,
     1215971899390074240. The first is checkable by hand:
     rotl (2 * 5, 7) * 9 = 1280 * 9.
   - The jump polynomials are the constants of Vigna's xoshiro256starstar.c.
     Before pinning the values below, the polynomials were checked to act as
     the 2^128-th and 2^192-th powers of the transition matrix over GF(2)
     (256 x 256, repeated squaring) in an independent implementation; the
     pinned states and outputs come from that implementation.
   - Pcg32 on stream 54 with seed 42 is the PCG reference demo; other streams
     are pinned from the independent implementation of pcg32_srandom_r. *)

functor StateRoundTrip (structure R : RANDOM_GEN
                        val name : string
                        val size : int) =
struct
  fun run () =
    let
      val s0 = R.seed 0wxC0FFEE
      (* a state in mid-stream, after some helper use *)
      val (_, s1) = R.words 17 s0
      val (_, s2) = R.intRange (0, 1000) s1
      val ws = R.toWords s2
      val () = Harness.checkInt (name ^ " toWords length") (size, List.length ws)
      val () = Harness.check (name ^ " fromWords (toWords s) continues the stream")
                 (case R.fromWords ws of
                      NONE => false
                    | SOME r =>
                        #1 (R.words 100 r) = #1 (R.words 100 s2)
                        andalso R.toWords r = ws)
      val () = Harness.check (name ^ " toWords tracks next")
                 (case R.fromWords ws of
                      NONE => false
                    | SOME r => R.toWords (#2 (R.next r)) = R.toWords (#2 (R.next s2))
                                andalso R.toWords (#2 (R.next r)) <> ws)
      val () = Harness.check (name ^ " fromWords [] is NONE")
                 (not (isSome (R.fromWords [])))
      val () = Harness.check (name ^ " fromWords one word short is NONE")
                 (not (isSome (R.fromWords (tl ws))))
      val () = Harness.check (name ^ " fromWords one word long is NONE")
                 (not (isSome (R.fromWords (0w1 :: ws))))
    in
      ()
    end
end

structure StateTests =
struct
  structure W = Word64
  structure X = Xoshiro256ss
  structure P = Pcg32

  structure RtSM = StateRoundTrip (structure R = SplitMix64 val name = "SplitMix64" val size = 1)
  structure RtSS = StateRoundTrip (structure R = Xoshiro256ss val name = "Xoshiro256ss" val size = 4)
  structure RtPP = StateRoundTrip (structure R = Xoshiro256pp val name = "Xoshiro256pp" val size = 4)
  structure RtP  = StateRoundTrip (structure R = Xoshiro256p val name = "Xoshiro256p" val size = 4)
  structure RtXR = StateRoundTrip (structure R = Xoroshiro128pp val name = "Xoroshiro128pp" val size = 2)
  structure RtPC = StateRoundTrip (structure R = Pcg32 val name = "Pcg32" val size = 2)

  val checkWords = Support.checkWords

  fun iter f 0 s = s
    | iter f n s = iter f (n - 1) (f s)

  fun run () =
    let
      val _ = Harness.section "toWords / fromWords round trip"
      val () = ( RtSM.run (); RtSS.run (); RtPP.run (); RtP.run ()
               ; RtXR.run (); RtPC.run () )

      val _ = Harness.section "toWords / fromWords values"
      val () = checkWords "SplitMix64 state is the seed"
                 ([0wx5], SplitMix64.toWords (SplitMix64.seed 0wx5))
      val () = checkWords "SplitMix64 state advances by the golden gamma"
                 ([0wx9E3779B97F4A7C1A],
                  SplitMix64.toWords (#2 (SplitMix64.next (SplitMix64.seed 0wx5))))
      (* seed is the identity, so seeds s and s + gamma give one stream
         shifted by one output (documented in the README) *)
      val () = checkWords "SplitMix64 seeds a golden gamma apart overlap"
                 (tl (#1 (SplitMix64.words 9 (SplitMix64.seed 0w123))),
                  #1 (SplitMix64.words 8
                        (SplitMix64.seed (W.+ (0w123, 0wx9E3779B97F4A7C15)))))
      val () = Harness.check "SplitMix64 fromWords accepts any single word"
                 (isSome (SplitMix64.fromWords [0w0])
                  andalso #1 (SplitMix64.next (valOf (SplitMix64.fromWords [0w0])))
                          = 0wxE220A8397B1DCDAF)
      val sm4 = [0wxE220A8397B1DCDAF, 0wx6E789E6AA1B965F4,
                 0wx06C45D188009454F, 0wxF88BB8A8724C81EC]
      val () = checkWords "xoshiro256 seed 0 state is four SplitMix64 outputs"
                 (sm4, X.toWords (X.seed 0w0))
      val () = checkWords "all three xoshiro256 generators seed alike"
                 (X.toWords (X.seed 0w99), Xoshiro256pp.toWords (Xoshiro256pp.seed 0w99))
      val () = checkWords "all three xoshiro256 generators seed alike (+)"
                 (X.toWords (X.seed 0w99), Xoshiro256p.toWords (Xoshiro256p.seed 0w99))
      val () = checkWords "xoroshiro128 seed 0 state is two SplitMix64 outputs"
                 (List.take (sm4, 2), Xoroshiro128pp.toWords (Xoroshiro128pp.seed 0w0))
      val () = Harness.check "xoshiro256 all-zero state is NONE"
                 (not (isSome (X.fromWords [0w0, 0w0, 0w0, 0w0]))
                  andalso not (isSome (Xoshiro256pp.fromWords [0w0, 0w0, 0w0, 0w0]))
                  andalso not (isSome (Xoshiro256p.fromWords [0w0, 0w0, 0w0, 0w0])))
      val () = Harness.check "xoshiro256 state with one nonzero word is accepted"
                 (List.all (fn ws => isSome (X.fromWords ws))
                    [[0w1, 0w0, 0w0, 0w0], [0w0, 0w1, 0w0, 0w0],
                     [0w0, 0w0, 0w1, 0w0], [0w0, 0w0, 0w0, 0w1]])
      val () = Harness.check "xoroshiro128 all-zero state is NONE, others accepted"
                 (not (isSome (Xoroshiro128pp.fromWords [0w0, 0w0]))
                  andalso isSome (Xoroshiro128pp.fromWords [0w0, 0w1])
                  andalso isSome (Xoroshiro128pp.fromWords [0w1, 0w0]))
      val () = checkWords "Pcg32 seed 42 state and increment"
                 ([0wx185706B82C2E03F8, 0wx6D], P.toWords (P.seed 0w42))
      val () = Harness.check "Pcg32 even increment is NONE"
                 (not (isSome (P.fromWords [0w1, 0w0]))
                  andalso not (isSome (P.fromWords [0wx185706B82C2E03F8, 0wx6C])))
      val () = Harness.check "Pcg32 restored state gives the reference stream"
                 (case P.fromWords [0wx185706B82C2E03F8, 0wx6D] of
                      NONE => false
                    | SOME s => #1 (P.words 3 s)
                                = [0wxA15C02B7, 0wx7B47F409, 0wxBA1D3330])

      val _ = Harness.section "xoshiro256** from an explicit state"
      val s1234 = valOf (X.fromWords [0w1, 0w2, 0w3, 0w4])
      val () = Harness.checkStringList "state 1,2,3,4 outputs"
                 (["11520", "0", "1509978240", "1215971899390074240"],
                  List.map (W.fmt StringCvt.DEC) (#1 (X.words 4 s1234)))
      val () = checkWords "state after one step"
                 ([0wx7, 0wx0, 0wx40002, 0wxC00000000000],
                  X.toWords (#2 (X.next s1234)))

      val _ = Harness.section "xoshiro256 jump / longJump"
      val x0 = X.seed 0w0
      val () = checkWords "jump (seed 0) then two outputs"
                 ([0wx376215EDC846D62C, 0wx57C0611DE8350CA7],
                  #1 (X.words 2 (X.jump x0)))
      val () = checkWords "jump (seed 0) state"
                 ([0wxFEE4F58CD4A88D82, 0wxEB57CB7870F7D5A3,
                   0wx076F2D192BD2720F, 0wxB0A71CB77110D77B],
                  X.toWords (X.jump x0))
      val () = checkWords "longJump (seed 0) state"
                 ([0wxAF65DFEBC3F98B67, 0wxBB26B6403A6DD452,
                   0wxBF68673518D166BD, 0wx4C9939968279FFA0],
                  X.toWords (X.longJump x0))
      val () = checkWords "longJump (seed 0) then two outputs"
                 ([0wxE704A522A72937EB, 0wx48C8F6CC958E7583],
                  #1 (X.words 2 (X.longJump x0)))
      val () = checkWords "jump from state 1,2,3,4"
                 ([0wx8C7A153956B5F3D1, 0wx701F1A713401D85E,
                   0wx6527F66A65469085, 0wx8386B786C4408050],
                  X.toWords (X.jump s1234))
      fun step s = #2 (X.next s)
      val x5 = iter step 5 x0
      val () = checkWords "jump commutes with next"
                 (X.toWords (X.jump x5), X.toWords (iter step 5 (X.jump x0)))
      val () = checkWords "longJump commutes with next"
                 (X.toWords (X.longJump x5), X.toWords (iter step 5 (X.longJump x0)))
      val () = checkWords "jump commutes with longJump"
                 (X.toWords (X.jump (X.longJump x0)), X.toWords (X.longJump (X.jump x0)))
      val () = Harness.check "jump, longJump and identity are three different states"
                 (X.toWords (X.jump x0) <> X.toWords x0
                  andalso X.toWords (X.longJump x0) <> X.toWords x0
                  andalso X.toWords (X.jump x0) <> X.toWords (X.longJump x0))
      val () = Harness.check "jumped substreams share no early output"
                 (let val a = #1 (X.words 200 x0)
                      val b = #1 (X.words 200 (X.jump x0))
                  in List.all (fn w => not (List.exists (fn v => v = w) b)) a end)
      val () = checkWords "the three xoshiro256 generators share jump"
                 (X.toWords (X.jump x0),
                  Xoshiro256pp.toWords (Xoshiro256pp.jump (Xoshiro256pp.seed 0w0)))
      val () = checkWords "the three xoshiro256 generators share jump (+)"
                 (X.toWords (X.jump x0),
                  Xoshiro256p.toWords (Xoshiro256p.jump (Xoshiro256p.seed 0w0)))
      val () = checkWords "the three xoshiro256 generators share longJump"
                 (X.toWords (X.longJump x0),
                  Xoshiro256pp.toWords (Xoshiro256pp.longJump (Xoshiro256pp.seed 0w0)))
      val () = checkWords "the three xoshiro256 generators share longJump (+)"
                 (X.toWords (X.longJump x0),
                  Xoshiro256p.toWords (Xoshiro256p.longJump (Xoshiro256p.seed 0w0)))
      val () = Harness.check "jump leaves the helpers usable"
                 (let val (d, _) = X.intRange (1, 6) (X.jump x0)
                  in d >= 1 andalso d <= 6 end)

      val _ = Harness.section "Pcg32 seedStream"
      val p0 = P.seed 0w42
      val () = checkWords "seedStream {42, 54} is seed 42"
                 (P.toWords p0, P.toWords (P.seedStream {seed = 0w42, stream = 0w54}))
      val p1 = P.seedStream {seed = 0w42, stream = 0w1}
      val () = checkWords "stream 1 state and increment"
                 ([0wx8667EBF676475AEC, 0wx3], P.toWords p1)
      val () = checkWords "stream 1 outputs"
                 ([0wx4DF1CCF9, 0wxE5838752, 0wx58ED9E10, 0wxF3E37B51],
                  #1 (P.words 4 p1))
      val () = Harness.check "streams 0..7 give eight different sequences"
                 (let
                    val outs =
                      List.tabulate (8, fn i =>
                        #1 (P.words 6 (P.seedStream {seed = 0w42,
                                                     stream = W.fromInt i})))
                    fun uniq [] = true
                      | uniq (x :: xs) =
                          not (List.exists (fn y => y = x) xs) andalso uniq xs
                  in uniq outs end)
      val () = Harness.check "stream increment is 2 * stream + 1"
                 (List.all
                    (fn k => List.nth (P.toWords (P.seedStream {seed = 0w0, stream = k}), 1)
                             = W.+ (W.* (k, 0w2), 0w1))
                    [0w0, 0w1, 0w54, 0wx7FFFFFFFFFFFFFFF])
      val () = checkWords "the top bit of the stream is ignored"
                 (P.toWords p0,
                  P.toWords (P.seedStream {seed = 0w42, stream = 0wx8000000000000036}))
      val () = Harness.check "seedStream states support the helpers"
                 (let val (d, _) = P.intRange (1, 6) p1 in d >= 1 andalso d <= 6 end)

      val _ = Harness.section "Pcg32 advance"
      fun pstep s = #2 (P.next s)
      (* advance n = n calls of next, for every n in 0..1000 *)
      fun upTo (n, s) =
        n > 1000
        orelse (P.toWords (P.advance (W.fromInt n) p0) = P.toWords s
                andalso upTo (n + 1, pstep s))
      val () = Harness.check "advance n is n calls of next, n = 0..1000" (upTo (0, p0))
      val () = Harness.check "advance n on stream 1, n = 0..200"
                 (let fun go (n, s) =
                        n > 200
                        orelse (P.toWords (P.advance (W.fromInt n) p1) = P.toWords s
                                andalso go (n + 1, pstep s))
                  in go (0, p1) end)
      val () = checkWords "advance 0 is the identity"
                 (P.toWords p0, P.toWords (P.advance 0w0 p0))
      val p3 = iter pstep 3 p0
      val () = checkWords "advance (0 - 3) steps back three"
                 (P.toWords p0, P.toWords (P.advance (W.- (0w0, 0w3)) p3))
      val () = checkWords "advance (2^64 - 1) steps back one"
                 (P.toWords p0, P.toWords (P.advance 0wxFFFFFFFFFFFFFFFF (pstep p0)))
      val () = checkWords "advance 10^12 pinned"
                 ([0wx56C03D99C1AFF3F8, 0wx6D], P.toWords (P.advance 0w1000000000000 p0))
      val () = checkWords "output after advance 10^12"
                 ([0wx4E760141], [#1 (P.next (P.advance 0w1000000000000 p0))])
      val a : W.word = 0wxDEADBEEF12345
      val b : W.word = 0wxFFFFFFF000000001
      val () = checkWords "advance a (advance b s) = advance (a + b) s"
                 (P.toWords (P.advance (W.+ (a, b)) p0),
                  P.toWords (P.advance a (P.advance b p0)))
      val half : W.word = 0wx8000000000000000
      val () = checkWords "advance 2^63 twice is a full period"
                 (P.toWords p0, P.toWords (P.advance half (P.advance half p0)))
      val () = Harness.check "advance 2^63 once is not the identity"
                 (P.toWords (P.advance half p0) <> P.toWords p0)
      val () = Harness.check "advance keeps the stream"
                 (List.nth (P.toWords (P.advance 0w12345 p1), 1) = 0w3)
    in
      ()
    end
end
