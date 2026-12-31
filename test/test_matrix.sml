(* test_matrix.sml -- applies ExtTests (test_ext.sml) to each generator.

   The pinned values come from seed 2024 in an independent implementation.
   `ref64`/`ref32`/`ref53` restate, from raw outputs only, how each generator
   forms 64, 32 and 53 uniform bits:
   and `byteUnit`/`refUnit` how `bytes` groups them (eight bytes per 64-bit
   draw; four bytes per raw output on Pcg32):
     64-bit generators   one output; its high 32; its high 53
     Pcg32               two outputs joined (first high); one output;
                         the high 53 of the joined pair
     Xoshiro256p         high 53 of one output above high 11 of the next;
                         high 32 of one output; high 53 of one output *)

structure MatrixTests =
struct
  structure W = Word64

  fun hi32 next s = let val (w, s') = next s in (W.>> (w, 0w32), s') end
  fun hi53 next s = let val (w, s') = next s in (W.>> (w, 0w11), s') end

  structure SM = ExtTests
    (structure R = SplitMix64
     val name = "SplitMix64"
     val ref64 = R.next
     val ref32 = hi32 R.next
     val ref53 = hi53 R.next
     val topBit = 0w63 : Word.word
     val byteUnit = 8
     val refUnit = ref64
     val pins =
       { real01 = "5609373277557213", bools = "1000110100011101"
       , dice = [2, 3, 4, 2, 3, 2, 6, 3, 5, 2], wide = ~434825656
       , shuffle = [10, 1, 7, 4, 5, 3, 6, 8, 9, 2], word32 = "9F6D8FEC"
       , below1000 = "461", belowWide = "1017709260268"
       , belowBig = "1793612131670815442", bytes9 = "D5EC8EF8EC8F6D9FD2"
       , real01Open = "5609373277557213", sample4 = [1, 9, 0, 8]
       , choose = 101, perm8 = [4, 7, 1, 2, 6, 3, 0, 5] })

  structure SS = ExtTests
    (structure R = Xoshiro256ss
     val name = "Xoshiro256ss"
     val ref64 = R.next
     val ref32 = hi32 R.next
     val ref53 = hi53 R.next
     val topBit = 0w63 : Word.word
     val byteUnit = 8
     val refUnit = ref64
     val pins =
       { real01 = "502537669212910", bools = "0100100010111010"
       , dice = [5, 4, 6, 6, 4, 2, 1, 5, 2, 5], wide = 290742232
       , shuffle = [6, 5, 7, 1, 3, 10, 8, 2, 4, 9], word32 = "E48715A"
       , below1000 = "518", belowWide = "386873392151"
       , belowBig = "1029197146548041518", bytes9 = "2E77D7135A71480E65"
       , real01Open = "502537669212911", sample4 = [8, 4, 3, 1]
       , choose = 108, perm8 = [2, 0, 4, 3, 1, 7, 5, 6] })

  structure PP = ExtTests
    (structure R = Xoshiro256pp
     val name = "Xoshiro256pp"
     val ref64 = R.next
     val ref32 = hi32 R.next
     val ref53 = hi53 R.next
     val topBit = 0w63 : Word.word
     val byteUnit = 8
     val refUnit = ref64
     val pins =
       { real01 = "4723659389402544", bools = "1000111100111001"
       , dice = [2, 6, 1, 1, 1, 4, 6, 4, 6, 2], wide = 1077897227
       , shuffle = [8, 2, 5, 10, 6, 1, 7, 9, 3, 4], word32 = "8641253F"
       , below1000 = "833", belowWide = "272936057550"
       , belowBig = "5440047934801865465", bytes9 = "D182ED8F3F254186F9"
       , real01Open = "4723659389402545", sample4 = [3, 0, 4, 9]
       , choose = 103, perm8 = [4, 7, 6, 5, 2, 0, 3, 1] })

  structure P = ExtTests
    (structure R = Xoshiro256p
     val name = "Xoshiro256p"
     fun ref64 s =
       let
         val (a, s1) = R.next s
         val (b, s2) = R.next s1
       in
         (W.orb (W.<< (W.>> (a, 0w11), 0w11), W.>> (b, 0w53)), s2)
       end
     val ref32 = hi32 R.next
     val ref53 = hi53 R.next
     val topBit = 0w63 : Word.word
     val byteUnit = 8
     val refUnit = ref64
     val pins =
       { real01 = "6655890311931220", bools = "1100100101110111"
       , dice = [5, 2, 6, 6, 5, 1, 1, 2, 3, 2], wide = 310267248
       , shuffle = [3, 8, 2, 10, 7, 9, 4, 6, 5, 1], word32 = "BD2BF9CD"
       , below1000 = "220", belowWide = "546428960721"
       , belowBig = "1297501011695626560", bytes9 = "1CA72AA7CDF92BBD40"
       , real01Open = "6655890311931221", sample4 = [0, 5, 7, 6]
       , choose = 100, perm8 = [1, 6, 0, 2, 7, 5, 3, 4] })

  structure XR = ExtTests
    (structure R = Xoroshiro128pp
     val name = "Xoroshiro128pp"
     val ref64 = R.next
     val ref32 = hi32 R.next
     val ref53 = hi53 R.next
     val topBit = 0w63 : Word.word
     val byteUnit = 8
     val refUnit = ref64
     val pins =
       { real01 = "1151967771950027", bools = "0101000011001001"
       , dice = [1, 3, 4, 1, 3, 5, 1, 3, 3, 4], wide = ~1636150803
       , shuffle = [2, 8, 10, 1, 9, 3, 5, 4, 6, 7], word32 = "20BDAB2E"
       , below1000 = "696", belowWide = "200638279115"
       , belowBig = "2359229996953656696", bytes9 = "785DDEB72EABBD208C"
       , real01Open = "1151967771950027", sample4 = [6, 0, 5, 7]
       , choose = 106, perm8 = [2, 5, 6, 7, 1, 3, 4, 0] })

  structure PC = ExtTests
    (structure R = Pcg32
     val name = "Pcg32"
     fun ref64 s =
       let
         val (a, s1) = R.next s
         val (b, s2) = R.next s1
       in
         (W.orb (W.<< (a, 0w32), b), s2)
       end
     val ref32 = R.next
     fun ref53 s = let val (w, s') = ref64 s in (W.>> (w, 0w11), s') end
     val topBit = 0w31 : Word.word
     val byteUnit = 4
     val refUnit = R.next
     val pins =
       { real01 = "6141282211314493", bools = "1010101111101101"
       , dice = [4, 1, 1, 4, 3, 6, 5, 5, 5, 4], wide = 928391557
       , shuffle = [6, 4, 2, 5, 9, 7, 10, 3, 1, 8], word32 = "AE8BB585"
       , below1000 = "557", belowWide = "572725140683"
       , belowBig = "2268076381321320724", bytes9 = "85B58BAEBEEED95DFA"
       , real01Open = "6141282211314493", sample4 = [7, 1, 4, 5]
       , choose = 107, perm8 = [1, 4, 2, 7, 6, 0, 3, 5] })

  fun run () =
    ( SM.run (); SS.run (); PP.run (); P.run (); XR.run (); PC.run () )
end
