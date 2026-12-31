(* test_family.sml -- xoshiro256++, xoshiro256+ and xoroshiro128++ raw
   streams, and a hand-written generator built with RandomCore.

   Reference: Blackman & Vigna's xoshiro256plusplus.c, xoshiro256plus.c and
   xoroshiro128plusplus.c define the algorithms; those files carry no test
   vectors. The vectors below start from the small explicit states (1,2,3,4)
   and (1,2): they are the opening outputs of the `reference` tests of the
   Rust rand_xoshiro crate (rust-random/rngs) for these generators, and were
   also computed here with an independent implementation of the reference
   code. The first of each is checkable by hand:
     xoshiro256++   rotl (1 + 4, 23) + 1 = 5 * 2^23 + 1 = 41943041
     xoshiro256+    1 + 4 = 5
     xoroshiro128++ rotl (1 + 2, 17) + 1 = 3 * 2^17 + 1 = 393217 *)

structure FamilyTests =
struct
  structure W = Word64
  val checkWords = Support.checkWords
  fun decs ws = List.map (W.fmt StringCvt.DEC) ws

  (* The documented way to add a generator: a RANDOM_CORE and RandomCore.
     A counter is not random, which makes every helper's result computable
     by hand. *)
  structure Counter =
    RandomCore (
      struct
        type state = Word64.word
        fun seed w = w
        fun next s = (s, Word64.+ (s, 0w1))
      end)

  (* A client generator with 16 bits per output, built with PrngHelpers:
     the low 16 bits of a counter; next64 joins four outputs, first highest. *)
  structure Narrow =
    PrngHelpers (
      struct
        type state = Word64.word
        fun seed w = w
        fun next s = (Word64.andb (s, 0wxFFFF), Word64.+ (s, 0w1))
        val bits = 16
        fun next64 s =
          let
            val (a, s1) = next s
            val (b, s2) = next s1
            val (c, s3) = next s2
            val (d, s4) = next s3
            fun sh (x, k) = Word64.<< (x, k)
          in
            (Word64.orb (Word64.orb (sh (a, 0w48), sh (b, 0w32)),
                         Word64.orb (sh (c, 0w16), d)), s4)
          end
      end)

  (* The result of RandomCore still matches the original signature. *)
  structure CounterAsRandom : RANDOM = Counter
  structure C = Counter

  fun run () =
    let
      val _ = Harness.section "xoshiro256++ golden"
      val pp = valOf (Xoshiro256pp.fromWords [0w1, 0w2, 0w3, 0w4])
      val () = Harness.checkStringList "xoshiro256++ from state 1,2,3,4"
                 (["41943041", "58720359", "3588806011781223",
                   "3591011842654386", "9228616714210784205",
                   "9973669472204895162"],
                  decs (#1 (Xoshiro256pp.words 6 pp)))
      val () = checkWords "xoshiro256++ seed 0"
                 ([0wx53175D61490B23DF, 0wx61DA6F3DC380D507,
                   0wx5C0FDF91EC9A7BFC, 0wx02EEBF8C3BBE5E1A],
                  #1 (Xoshiro256pp.words 4 (Xoshiro256pp.seed 0w0)))
      val () = checkWords "xoshiro256++ seed 0x1234, first 8"
                 ([0wx90F04D8EB6E86AB7, 0wxA4D43DE824364EC2,
                   0wx328AFD223E55C09C, 0wxEF51B3EFC9E8CF18,
                   0wx6E9CECB1524379C5, 0wx2231CF91567B40BE,
                   0wx46690ABD2FFC8134, 0wxE72C526BD82FBEBB],
                  #1 (Xoshiro256pp.words 8 (Xoshiro256pp.seed 0wx1234)))

      val _ = Harness.section "xoshiro256+ golden"
      val p = valOf (Xoshiro256p.fromWords [0w1, 0w2, 0w3, 0w4])
      val () = Harness.checkStringList "xoshiro256+ from state 1,2,3,4"
                 (["5", "211106232532999", "211106635186183",
                   "9223759065350669058", "9250833439874351877",
                   "13862484359527728515"],
                  decs (#1 (Xoshiro256p.words 6 p)))
      val () = checkWords "xoshiro256+ seed 0"
                 ([0wxDAAC60E1ED6A4F9B, 0wx3156A1DA0DC08435,
                   0wxF9BA3E3285D046AB, 0wx4FD194611DBA7B01],
                  #1 (Xoshiro256p.words 4 (Xoshiro256p.seed 0w0)))
      val () = checkWords "xoshiro256+ seed 0x1234, first 8"
                 ([0wx0C645E63183C0DC2, 0wxFB5B77F95589B0F2,
                   0wx30824B7BAD9A7477, 0wx70CEA64332C99C46,
                   0wx98F83B51E4A4C390, 0wx391D0FE61179F76C,
                   0wx8FB9DDF2FAB28513, 0wx6683E13774244F44],
                  #1 (Xoshiro256p.words 8 (Xoshiro256p.seed 0wx1234)))
      (* the three share one transition: same state after the same steps *)
      val () = checkWords "xoshiro256 ++ and ** share the state transition"
                 (Xoshiro256ss.toWords (#2 (Xoshiro256ss.words 9 (Xoshiro256ss.seed 0w7))),
                  Xoshiro256pp.toWords (#2 (Xoshiro256pp.words 9 (Xoshiro256pp.seed 0w7))))
      val () = checkWords "xoshiro256 + and ** share the state transition"
                 (Xoshiro256ss.toWords (#2 (Xoshiro256ss.words 9 (Xoshiro256ss.seed 0w7))),
                  Xoshiro256p.toWords (#2 (Xoshiro256p.words 9 (Xoshiro256p.seed 0w7))))

      (* xoshiro256+ helpers read the high bits of an output, never the weak
         low ones. Output 0xDAAC60E1ED6A4F9B: top bit 1, top 53 bits
         0xDAAC60E1ED6A4F9B >> 11. *)
      val _ = Harness.section "xoshiro256+ helpers use the high bits"
      val q0 = Xoshiro256p.seed 0w0
      val (w0, q1) = Xoshiro256p.next q0
      val hi = W.>> (w0, 0w11)
      fun sameP (a, b) = Xoshiro256p.toWords a = Xoshiro256p.toWords b
      val (r, rS) = Xoshiro256p.real01 q0
      val () = Harness.check "real01 is (output >> 11) / 2^53, one output"
                 (Real.== (r, Real.fromLargeInt (W.toLargeInt hi) / 9007199254740992.0)
                  andalso sameP (rS, q1))
      val (bl, blS) = Xoshiro256p.bool q0
      val () = Harness.check "bool is the top bit, one output"
                 (bl andalso sameP (blS, q1))
      val (d, dS) = Xoshiro256p.intRange (1, 6) q0
      val () = Harness.check "intRange (1,6) is 1 + (output >> 11) mod 6"
                 (d = 1 + W.toInt (W.mod (hi, 0w6)) andalso sameP (dS, q1))
      val (wb, _) = Xoshiro256p.wordBelow 0w1024 q0
      val () = Harness.check "wordBelow 1024 is bits 11..20 of the output"
                 (wb = W.andb (hi, 0wx3FF))
      val (w32, _) = Xoshiro256p.word32 q0
      val () = Harness.checkString "word32 is the top 32 bits"
                 ("DAAC60E1", Word32.fmt StringCvt.HEX w32)

      val _ = Harness.section "xoroshiro128++ golden"
      val xr = valOf (Xoroshiro128pp.fromWords [0w1, 0w2])
      val () = Harness.checkStringList "xoroshiro128++ from state 1,2"
                 (["393217", "669327710093319", "1732421326133921491",
                   "11394790081659126983", "9555452776773192676",
                   "3586421180005889563"],
                  decs (#1 (Xoroshiro128pp.words 6 xr)))
      val () = checkWords "xoroshiro128++ seed 0"
                 ([0wx6F68E1E7E2646EE1, 0wxBF971B7F454094AD,
                   0wx48F2DE556F30DE38, 0wx6EA7C59F89BBFC75],
                  #1 (Xoroshiro128pp.words 4 (Xoroshiro128pp.seed 0w0)))
      val () = checkWords "xoroshiro128++ seed 0x1234, first 8"
                 ([0wxAF1A5552E05DABEB, 0wxA790F6751B3C9A5F,
                   0wxB4994AA70B78C9E8, 0wxD2811B2F52F64696,
                   0wxF44E1B9F75D8F8C0, 0wx9CC4F60DC8BBF99A,
                   0wx78F23E07468C1480, 0wxE14048E999968AF5],
                  #1 (Xoroshiro128pp.words 8 (Xoroshiro128pp.seed 0wx1234)))

      val _ = Harness.section "Prng aggregate"
      val () = Harness.check "Prng.* are the top-level structures"
                 (#1 (Prng.Xoshiro256pp.next (Prng.Xoshiro256pp.seed 0w0))
                    = 0wx53175D61490B23DF
                  andalso #1 (Prng.Xoshiro256p.next (Prng.Xoshiro256p.seed 0w0))
                    = 0wxDAAC60E1ED6A4F9B
                  andalso #1 (Prng.Xoroshiro128pp.next (Prng.Xoroshiro128pp.seed 0w0))
                    = 0wx6F68E1E7E2646EE1
                  andalso #1 (Prng.Xoshiro256ss.next (Prng.Xoshiro256ss.seed 0w0))
                    = 0wx99EC5F36CB75F2B4
                  andalso #1 (Prng.SplitMix64.next (Prng.SplitMix64.seed 0w0))
                    = 0wxE220A8397B1DCDAF
                  andalso #1 (Prng.Pcg32.next (Prng.Pcg32.seed 0w42)) = 0wxA15C02B7)

      (* A counter from s yields s, s+1, ...; every expected value below is
         worked out by hand from the helper's definition. *)
      val _ = Harness.section "RandomCore on a counter generator"
      fun take f n s =
        let fun loop (0, _, acc) = List.rev acc
              | loop (k, s, acc) = let val (v, s') = f s in loop (k - 1, s', v :: acc) end
        in loop (n, s, []) end
      val c0 = C.seed 0w0
      val () = checkWords "words" ([0w0, 0w1, 0w2], #1 (C.words 3 c0))
      val () = Harness.checkIntList "intRange (1,6): 1 + w mod 6"
                 ([1, 2, 3, 4, 5, 6, 1, 2], take (C.intRange (1, 6)) 8 c0)
      (* 2^64 mod 3 = 1, so exactly the top word 2^64 - 1 is rejected *)
      val top = C.seed 0wxFFFFFFFFFFFFFFFF
      val (rej, rejS) = C.intRange (0, 2) top
      val () = Harness.check "intRange rejects the one biased word and redraws"
                 (rej = 0 andalso #1 (C.next rejS) = 0w1)
      val (acc, accS) = C.intRange (0, 2) (C.seed 0wxFFFFFFFFFFFFFFFE)
      val () = Harness.check "intRange accepts the word just below the limit"
                 (acc = 2 andalso #1 (C.next accS) = 0wxFFFFFFFFFFFFFFFF)
      val (wbRej, _) = C.wordBelow 0w3 top
      val () = Harness.check "wordBelow rejects the same word" (wbRej = 0w0)
      (* i = 4, 3, 2, 1 draws j = w mod (i + 1) with w = 0, 1, 2, 3, so
         j = 0, 1, 2, 1: swap (4,0), (3,1), then two swaps in place. *)
      val () = Harness.checkIntList "shuffle [0..4]"
                 ([4, 3, 2, 1, 0], #1 (C.shuffle [0, 1, 2, 3, 4] c0))
      val () = Harness.checkIntList "shuffleVector [0..4]"
                 ([4, 3, 2, 1, 0],
                  Vector.foldr (op ::) []
                    (#1 (C.shuffleVector (Vector.fromList [0, 1, 2, 3, 4]) c0)))
      val () = Harness.checkIntList "permutation 5"
                 ([4, 3, 2, 1, 0], Vector.foldr (op ::) [] (#1 (C.permutation 5 c0)))
      (* sample: j = i + w mod (n - i) with w = 0, 1, 2: j = 0, 2, 4 *)
      val () = Harness.checkIntList "sample 3 of [10,11,12,13,14]"
                 ([10, 12, 14],
                  Vector.foldr (op ::) []
                    (#1 (C.sample 3 (Vector.fromList [10, 11, 12, 13, 14]) c0)))
      val () = Harness.checkIntList "choose: v[w mod n]"
                 ([7, 8, 9, 7], take (C.choose (Vector.fromList [7, 8, 9])) 4 c0)
      val () = Harness.check "bool is bit 63"
                 (not (#1 (C.bool c0))
                  andalso #1 (C.bool (C.seed 0wx8000000000000000))
                  andalso not (#1 (C.bool (C.seed 0wx7FFFFFFFFFFFFFFF))))
      val () = Harness.check "real01: 0, 1/2, and 1 - 2^-53 at the top"
                 (Real.== (#1 (C.real01 c0), 0.0)
                  andalso Real.== (#1 (C.real01 (C.seed 0wx8000000000000000)), 0.5)
                  andalso Real.== (#1 (C.real01 top), 1.0 - 1.0 / 9007199254740992.0)
                  (* the low 11 bits do not matter *)
                  andalso Real.== (#1 (C.real01 (C.seed 0wx7FF)), 0.0))
      val () = Harness.check "real01Open: 2^-53 at the bottom, 1 - 2^-53 at the top"
                 (Real.== (#1 (C.real01Open c0), 1.0 / 9007199254740992.0)
                  andalso Real.== (#1 (C.real01Open top), 1.0 - 1.0 / 9007199254740992.0)
                  andalso Real.== (#1 (C.real01Open (C.seed 0wx8000000000000000)),
                                   0.5 + 1.0 / 9007199254740992.0))
      val () = Harness.check "realRange (10, 20): 10 at 0, 15 at the midpoint"
                 (Real.== (#1 (C.realRange (10.0, 20.0) c0), 10.0)
                  andalso Real.== (#1 (C.realRange (10.0, 20.0)
                                         (C.seed 0wx8000000000000000)), 15.0)
                  andalso #1 (C.realRange (10.0, 20.0) top) <= 20.0
                  andalso #1 (C.realRange (10.0, 20.0) top) > 19.99)
      (* Exact results for bounds lo = a / 2^20, hi = b / 2^20 and
         u = k / 2^53 (counter seeded with k << 11), as m / 2^j. These three
         are cases where rounding the product and then the sum differs from a
         fused multiply-add, so they pin the arithmetic to the last bit on
         every compiler and target. *)
      fun big s = valOf (LargeInt.fromString s)
      fun exactRange (a, b, k, m, j) =
        let
          val lo = Real.fromLargeInt (big a) / 1048576.0
          val hi = Real.fromLargeInt (big b) / 1048576.0
          val s = C.seed (W.<< (W.fromLargeInt (big k), 0w11))
        in
          Real.== (#1 (C.realRange (lo, hi) s),
                   Real.fromLargeInt (big m) / Real.fromLargeInt (big j))
        end
      val () = Harness.check "realRange is exact to the last bit"
                 (List.all exactRange
                    [("~542016477", "3527249027", "5680172517175385",
                      "2122493422732095", "1099511627776"),
                     ("~808046351", "1670591937", "3572981513456373",
                      "1469528573607817", "8796093022208"),
                     ("~567828032", "1884227612", "5046347379550776",
                      "3380414260067347", "4398046511104")])
      val () = Harness.checkString "word32 is the high half"
                 ("ABCD1234",
                  Word32.fmt StringCvt.HEX (#1 (C.word32 (C.seed 0wxABCD123400000000))))
      val () = Harness.checkIntList "bytes 3: low bytes first"
                 ([8, 7, 6],
                  List.map Word8.toInt
                    (Word8Vector.foldr (op ::) []
                       (#1 (C.bytes 3 (C.seed 0wx0102030405060708)))))
      val () = Harness.checkIntList "bytes 10: second word continues"
                 ([8, 7, 6, 5, 4, 3, 2, 1, 9, 7],
                  List.map Word8.toInt
                    (Word8Vector.foldr (op ::) []
                       (#1 (C.bytes 10 (C.seed 0wx0102030405060708)))))
      (* for n = 2^63 + 1 only words up to 2^63 are accepted: 2^63 itself
         is returned, 2^64 - 1 is rejected and the counter wraps to 0 *)
      val () = Harness.check "wordBelow 2^63 + 1 accepts 2^63, rejects 2^64 - 1"
                 (#1 (C.wordBelow 0wx8000000000000001 (C.seed 0wx8000000000000000))
                  = 0wx8000000000000000
                  andalso #1 (C.wordBelow 0wx8000000000000001
                                (C.seed 0wxFFFFFFFFFFFFFFFF)) = 0w0)
      (* outputs 1234, 1235, 1236, ...: next64 = 0x1234123512361237 *)
      val _ = Harness.section "PrngHelpers on a 16-bit generator"
      val n0 = Narrow.seed 0wx1234
      val (nw, nS) = Narrow.word32 n0
      val () = Harness.checkString "word32 is the high half of next64, not 0"
                 ("12341235", Word32.fmt StringCvt.HEX nw)
      val () = Harness.check "word32 consumes one next64 (four outputs)"
                 (#1 (Narrow.next nS) = 0wx1238)
      val () = Harness.checkIntList "bytes 9: eight bytes per next64, low first"
                 ([0x37, 0x12, 0x36, 0x12, 0x35, 0x12, 0x34, 0x12, 0x3B],
                  List.map Word8.toInt
                    (Word8Vector.foldr (op ::) [] (#1 (Narrow.bytes 9 n0))))
      val () = Harness.check "bool is bit 15 of one output"
                 (not (#1 (Narrow.bool n0))
                  andalso #1 (Narrow.bool (Narrow.seed 0wx8000)))
      val () = Harness.checkIntList "intRange (1,6) is 1 + w mod 6 of one output"
                 ([0x1234 mod 6 + 1, 0x1235 mod 6 + 1],
                  take (Narrow.intRange (1, 6)) 2 n0)
      val (cr, _) = CounterAsRandom.intRange (1, 6) (CounterAsRandom.seed 0w4)
      val () = Harness.checkInt "a RandomCore result still matches RANDOM" (5, cr)
    in
      ()
    end
end
