(* demo.sml - seedable, pure pseudo-random generators. Each generator is seeded
   with a FIXED constant, so the streams are reproducible: the same words come
   out on every run and (since all arithmetic is masked Word64) on both
   compilers. Output is raw words in hex plus a couple of derived helpers
   (integer dice rolls, a shuffle), all integers/strings -- no reals printed. *)

structure SM = SplitMix64
structure XO = Xoshiro256ss
structure PC = Pcg32

fun hex width w = StringCvt.padLeft #"0" width (Word64.toString w)

val (sm, _) = SM.words 5 (SM.seed 0w0)
val () = print ("SplitMix64 (seed 0):   "
                ^ String.concatWith " " (List.map (hex 16) sm) ^ "\n")

val (xo, _) = XO.words 5 (XO.seed 0w0)
val () = print ("Xoshiro256** (seed 0): "
                ^ String.concatWith " " (List.map (hex 16) xo) ^ "\n")

val (pc, _) = PC.words 6 (PC.seed 0w42)
val () = print ("Pcg32 (seed 42):       "
                ^ String.concatWith " " (List.map (hex 8) pc) ^ "\n")

(* Unbiased integers in [1, 6], threading the pure state through ten draws. *)
fun roll 0 _ acc = List.rev acc
  | roll k st acc =
      let val (r, st') = SM.intRange (1, 6) st
      in roll (k - 1) st' (r :: acc) end
val dice = roll 10 (SM.seed 0w12345) []
val () = print ("10 dice rolls (seed 12345): "
                ^ String.concatWith " " (List.map Int.toString dice) ^ "\n")

(* Fisher-Yates shuffle of a fixed list. *)
val (perm, _) = SM.shuffle [1, 2, 3, 4, 5, 6, 7, 8, 9, 10] (SM.seed 0w777)
val () = print ("shuffle 1..10 (seed 777):   "
                ^ String.concatWith " " (List.map Int.toString perm) ^ "\n")

(* The rest of the xoshiro family shares the RANDOM interface. *)
structure PP = Xoshiro256pp
val (pp, _) = PP.words 3 (PP.seed 0w0)
val () = print ("Xoshiro256++ (seed 0): "
                ^ String.concatWith " " (List.map (hex 16) pp) ^ "\n")

(* Independent substreams: each `jump` is 2^128 steps ahead of the last. *)
val base = XO.seed 0w0
val lanes = [base, XO.jump base, XO.jump (XO.jump base)]
val () = print ("3 jump substreams, first word: "
                ^ String.concatWith " "
                    (List.map (fn s => hex 16 (#1 (XO.next s))) lanes) ^ "\n")

(* Pcg32: pick a stream, skip ahead in O(log n), checkpoint and restore. *)
val p1 = PC.seedStream {seed = 0w42, stream = 0w1}
val (afterSkip, _) = PC.next (PC.advance 0w1000000 p1)
val () = print ("Pcg32 stream 1, after skipping 1000000: " ^ hex 8 afterSkip ^ "\n")
val saved = PC.toWords p1
val restored = valOf (PC.fromWords saved)
val () = print ("Pcg32 state restored from words: "
                ^ Bool.toString (#1 (PC.next restored) = #1 (PC.next p1)) ^ "\n")

(* Bytes, a sample without replacement, and a uniform choice. *)
val (bs, st1) = SM.bytes 8 (SM.seed 0w2024)
val () = print ("8 bytes (seed 2024):        "
                ^ String.concatWith " "
                    (List.map (fn b => StringCvt.padLeft #"0" 2 (Word8.toString b))
                              (Word8Vector.foldr (op ::) [] bs)) ^ "\n")
val deck = Vector.tabulate (52, fn i => i + 1)
val (hand, st2) = SM.sample 5 deck st1
val () = print ("5 of 52 without replacement: "
                ^ String.concatWith " "
                    (List.map Int.toString (Vector.foldr (op ::) [] hand)) ^ "\n")
val (pick, _) = SM.choose (Vector.fromList ["rock", "paper", "scissors"]) st2
val () = print ("choose: " ^ pick ^ "\n")
