(* Tests for sml-poker: a 5/6/7-card poker hand evaluator.

   The exhaustive-enumeration section walks all C(52,5) = 2,598,960 5-card
   hands from a standard 52-card deck and checks the classifier's category
   counts against the well-documented standard poker combinatorics (see
   Wikipedia, "Poker probability" -- the 5-card-hand-category table: 40
   straight flushes [incl. 4 royal flushes], 624 four-of-a-kinds, 3744 full
   houses, 5108 flushes, 10200 straights, 54912 three-of-a-kinds, 123552
   two-pairs, 1098240 one-pairs, 1302540 high-card hands, summing to
   C(52,5) = 2598960). This is a strong, self-checking oracle: it is very
   hard for a classifier bug to produce exactly these nine numbers by
   accident. The remaining sections check specific hand-vs-hand comparisons
   by hand (full house vs flush, kicker tie-breaks, the ace-low "wheel"
   straight, etc.) plus round-trip/helper checks and permutation-invariance
   properties (sml-check). *)

structure Tests =
struct
  open Harness
  open Poker

  fun cardOf s =
    case cardFromString s of
        SOME c => c
      | NONE => raise Fail ("test bug: bad card literal " ^ s)

  fun hand ss = map cardOf ss

  fun checkCategory name (expected, actual) =
    Harness.checkString name (categoryName expected, categoryName actual)

  fun checkHand name (expCat, expKick) hr =
    (checkCategory (name ^ " category") (expCat, categoryOf hr);
     Harness.checkIntList (name ^ " kickers") (expKick, kickersOf hr))

  fun showCards cards = "[" ^ String.concatWith "," (map cardToString cards) ^ "]"

  fun runAll () =
    let

      (* ---------------------------------------------------------- *)
      val () = section "Card / suit / rank helpers"
      val () = checkString "suitToChar Clubs"    ("C", str (suitToChar Clubs))
      val () = checkString "suitToChar Diamonds" ("D", str (suitToChar Diamonds))
      val () = checkString "suitToChar Hearts"   ("H", str (suitToChar Hearts))
      val () = checkString "suitToChar Spades"   ("S", str (suitToChar Spades))
      val () = check "suitOfChar 'h' -> Hearts (case-insensitive)"
                 (suitOfChar #"h" = SOME Hearts)
      val () = check "suitOfChar 'X' -> NONE" (suitOfChar #"X" = NONE)
      val () = checkString "rankToString 10" ("T", rankToString 10)
      val () = checkString "rankToString 14" ("A", rankToString 14)
      val () = checkString "rankToString 9"  ("9", rankToString 9)
      val () = check "rankOfString \"K\" -> SOME 13" (rankOfString "K" = SOME 13)
      val () = check "rankOfString \"1\" -> NONE" (rankOfString "1" = NONE)
      val () = checkString "cardToString (mkCard (14,Spades))" ("AS", cardToString (mkCard (14, Spades)))
      val () = check "cardFromString \"td\" round-trips (case-insensitive)"
                 (cardFromString "td" = SOME { rank = 10, suit = Diamonds })
      val () = check "cardFromString bad string -> NONE" (cardFromString "ZZ" = NONE)
      val () = checkRaises "mkCard rank 1 raises InvalidHand" (fn () => mkCard (1, Clubs))
      val () = checkRaises "mkCard rank 15 raises InvalidHand" (fn () => mkCard (15, Clubs))

      (* ---------------------------------------------------------- *)
      val () = section "fullDeck"
      val () = checkInt "fullDeck has 52 cards" (52, length fullDeck)
      val () = check "fullDeck has no duplicate cards"
                 (length (List.foldl
                            (fn (c, acc) => if List.exists (fn c' => c' = c) acc
                                            then acc else c :: acc)
                            [] fullDeck) = 52)
      val () = check "every rank 2..14 appears exactly 4 times"
                 (List.all (fn r => List.length (List.filter (fn c => #rank c = r) fullDeck) = 4)
                           (List.tabulate (13, fn i => i + 2)))

      (* ---------------------------------------------------------- *)
      val () = section "combinations helper"
      val () = check "combinations 2 [1,2,3]"
                 (combinations 2 [1,2,3] = [[1,2],[1,3],[2,3]])
      val () = check "combinations 0 [1,2] = [[]]" (combinations 0 [1,2] = [[]])
      val () = check "combinations 3 [1,2] = []" (combinations 3 [1,2] = ([] : int list list))
      val () = checkInt "combinations 5 of 7 elements has C(7,5)=21 entries"
                 (21, length (combinations 5 [1,2,3,4,5,6,7]))

      (* ---------------------------------------------------------- *)
      val () = section "evaluate5: category classification (hand-picked examples)"

      val royalFlush = hand ["AS","KS","QS","JS","TS"]
      val () = checkHand "royal flush" (StraightFlush, [14]) (evaluate5 royalFlush)

      val straightFlush9 = hand ["9H","8H","7H","6H","5H"]
      val () = checkHand "9-high straight flush" (StraightFlush, [9]) (evaluate5 straightFlush9)

      val steelWheel = hand ["5C","4C","3C","2C","AC"]
      val () = checkHand "wheel (A-2-3-4-5) straight flush" (StraightFlush, [5]) (evaluate5 steelWheel)

      val quadSevens = hand ["7C","7D","7H","7S","2C"]
      val () = checkHand "four sevens, deuce kicker" (FourOfAKind, [7,2]) (evaluate5 quadSevens)

      val kingsFullOfTwos = hand ["KC","KD","KH","2S","2C"]
      val () = checkHand "kings full of twos" (FullHouse, [13,2]) (evaluate5 kingsFullOfTwos)

      val nutFlush = hand ["2C","5C","9C","JC","KC"]
      val () = checkHand "king-high club flush" (Flush, [13,11,9,5,2]) (evaluate5 nutFlush)

      val nineHighStraight = hand ["9C","8D","7H","6S","5C"]
      val () = checkHand "9-high straight (rainbow)" (Straight, [9]) (evaluate5 nineHighStraight)

      val wheel = hand ["5C","4D","3H","2S","AC"]
      val () = checkHand "wheel (A-2-3-4-5) straight, rainbow" (Straight, [5]) (evaluate5 wheel)

      val tripEights = hand ["8C","8D","8H","4S","2C"]
      val () = checkHand "three eights" (ThreeOfAKind, [8,4,2]) (evaluate5 tripEights)

      val twoPairJacksFours = hand ["JC","JD","4H","4S","2C"]
      val () = checkHand "jacks and fours" (TwoPair, [11,4,2]) (evaluate5 twoPairJacksFours)

      val pairQueens = hand ["QC","QD","9H","5S","2C"]
      val () = checkHand "pair of queens" (OnePair, [12,9,5,2]) (evaluate5 pairQueens)

      val highCard = hand ["KC","JD","8H","5S","2C"]
      val () = checkHand "king-high, no pair" (HighCard, [13,11,8,5,2]) (evaluate5 highCard)

      val () = checkRaises "evaluate5 on 4 cards raises InvalidHand"
                 (fn () => evaluate5 (hand ["2C","3C","4C","5C"]))
      val () = checkRaises "evaluate5 on 6 cards raises InvalidHand"
                 (fn () => evaluate5 (hand ["2C","3C","4C","5C","6C","7C"]))

      (* `card` is a plain record: ranks can be out of range without mkCard *)
      fun ofRanks rs =
        ListPair.map (fn (r, s) => { rank = r, suit = s } : card)
          (rs, [Clubs, Diamonds, Hearts, Spades, Clubs, Diamonds, Hearts])
      fun invalid f rs =
        (ignore (f (ofRanks rs)); false) handle InvalidHand _ => true | _ => false
      val () = check "evaluate5 on ranks 1..5 raises InvalidHand"
                 (invalid evaluate5 [1, 2, 3, 4, 5])
      val () = check "evaluate5 on four rank-1 cards raises InvalidHand"
                 (invalid evaluate5 [1, 1, 1, 1, 9])
      val () = check "evaluate5 on ranks ~1, 0, 15 raises InvalidHand"
                 (List.all (fn r => invalid evaluate5 [2, 3, 4, 6, r]) [~1, 0, 15])
      val () = check "evaluateBest on an out-of-range rank raises InvalidHand"
                 (List.all (fn r => invalid evaluateBest [2, 3, 4, 6, 7, 9, r]) [~1, 0, 1, 15]
                  andalso invalid evaluateBest [15, 3, 4, 6, 7, 9])
      val () = checkHand "ranks 2 and 14 are in range" (Straight, [5])
                 (evaluate5 (ofRanks [14, 2, 3, 4, 5]))

      (* ---------------------------------------------------------- *)
      val () = section "compare: category dominates rank (regression against naive numeric encodings)"
      (* the wheel's numeric kicker (5) is smaller than three-of-a-kind's (8),
         so a buggy "single-number" encoding could rank trips above a wheel
         straight; category must dominate. *)
      val () = check "any straight beats any three-of-a-kind"
                 (beats (evaluate5 wheel, evaluate5 tripEights))
      val () = check "straight flush beats four of a kind"
                 (beats (evaluate5 straightFlush9, evaluate5 quadSevens))
      val () = check "four of a kind beats full house"
                 (beats (evaluate5 quadSevens, evaluate5 kingsFullOfTwos))
      val () = check "full house beats flush"
                 (beats (evaluate5 kingsFullOfTwos, evaluate5 nutFlush))
      val () = check "flush beats straight"
                 (beats (evaluate5 nutFlush, evaluate5 nineHighStraight))
      val () = check "straight beats three of a kind"
                 (beats (evaluate5 nineHighStraight, evaluate5 tripEights))
      val () = check "three of a kind beats two pair"
                 (beats (evaluate5 tripEights, evaluate5 twoPairJacksFours))
      val () = check "two pair beats one pair"
                 (beats (evaluate5 twoPairJacksFours, evaluate5 pairQueens))
      val () = check "one pair beats high card"
                 (beats (evaluate5 pairQueens, evaluate5 highCard))

      val () = section "compare: same-category kicker tie-breaks"
      val higherTrips = evaluate5 (hand ["9C","9D","9H","2S","3C"])
      val lowerTrips  = evaluate5 tripEights
      val () = check "higher trips beats lower trips regardless of kickers"
                 (beats (higherTrips, lowerTrips))

      val pairQueensBetterKicker = evaluate5 (hand ["QC","QD","9H","5S","3C"])
      val () = check "pair kicker tie-break: 9-5-3 beats 9-5-2"
                 (beats (pairQueensBetterKicker, evaluate5 pairQueens))

      val twoPairHigherSecond = evaluate5 (hand ["JC","JD","6H","6S","2C"])
      val () = check "two pair tie-break: JJ66 beats JJ44 (second pair higher)"
                 (beats (twoPairHigherSecond, evaluate5 twoPairJacksFours))

      val broadway = evaluate5 (hand ["AC","KD","QH","JS","TC"])
      val kingHighStraight = evaluate5 (hand ["KC","QD","JH","TS","9C"])
      val () = check "ace-high straight (broadway) beats king-high straight"
                 (beats (broadway, kingHighStraight))
      val () = check "king-high straight beats the wheel (ace plays low there)"
                 (beats (kingHighStraight, evaluate5 wheel))

      val flushAceKing = evaluate5 (hand ["AC","KC","9C","5C","2C"])
      val flushAceQueen = evaluate5 (hand ["AC","QC","9C","5C","2C"])
      val () = check "flush tie-break on second-highest card: AK94 beats AQ94"
                 (beats (flushAceKing, flushAceQueen))

      val quadSevensHighKicker = evaluate5 (hand ["7C","7D","7H","7S","9C"])
      val () = check "four of a kind tie-break on kicker: quad-7s+9 beats quad-7s+2"
                 (beats (quadSevensHighKicker, evaluate5 quadSevens))

      val fullHouseBetterPair = evaluate5 (hand ["KC","KD","KH","9S","9C"])
      val () = check "full house tie-break on pair: kings-full-of-nines beats kings-full-of-twos"
                 (beats (fullHouseBetterPair, evaluate5 kingsFullOfTwos))

      val () = section "compare / ties: identical rank across different suits"
      val flushAceKingHearts = evaluate5 (hand ["AH","KH","9H","5H","2H"])
      val () = check "two different-suit flushes with the same ranks tie"
                 (ties (flushAceKing, flushAceKingHearts))
      val () = check "a tied hand does not beat its twin"
                 (not (beats (flushAceKing, flushAceKingHearts)))
      val () = check "compare is reflexive" (compare (evaluate5 highCard, evaluate5 highCard) = EQUAL)

      (* ---------------------------------------------------------- *)
      val () = section "evaluateBest: 6/7-card Hold'em-style hands"
      val trippedAcesFullOfKings =
        hand ["AH","AD","AC","KH","KD","2C","3D"]   (* best 5: AAA KK *)
      val () = checkHand "7 cards -> best is aces full of kings"
                 (FullHouse, [14,13]) (evaluateBest trippedAcesFullOfKings)

      val boardStraight =
        hand ["5C","6D","7H","8S","9C","2D","2H"]   (* best 5: 5-6-7-8-9 straight, not the low pair *)
      val () = checkHand "7 cards -> straight beats the extra pair"
                 (Straight, [9]) (evaluateBest boardStraight)

      val sevenCardFlush =
        hand ["2C","5C","9C","JC","KC","AH","3D"]   (* 5 clubs among 7 cards *)
      val () = checkHand "7 cards -> best is the 5-card club flush"
                 (Flush, [13,11,9,5,2]) (evaluateBest sevenCardFlush)

      val sixCardTwoPair =
        hand ["JC","JD","4H","4S","2C","9D"]        (* best 5 keeps 9D kicker over 2C *)
      val () = checkHand "6 cards -> best is two pair, best kicker wins over the extra card"
                 (TwoPair, [11,4,9]) (evaluateBest sixCardTwoPair)

      val () = checkHand "evaluateBest on exactly 5 cards matches evaluate5"
                 (categoryOf (evaluate5 nutFlush), kickersOf (evaluate5 nutFlush))
                 (evaluateBest nutFlush)

      val () = checkRaises "evaluateBest on 4 cards raises InvalidHand"
                 (fn () => evaluateBest (hand ["2C","3C","4C","5C"]))
      val () = checkRaises "evaluateBest on 8 cards raises InvalidHand"
                 (fn () => evaluateBest (hand ["2C","3C","4C","5C","6C","7C","8C","9C"]))

      (* ---------------------------------------------------------- *)
      val () = section "Exhaustive enumeration: all C(52,5) = 2,598,960 5-card hands \
                       \(reference: Wikipedia \"Poker probability\", standard-deck combinatorics)"

      val deckArr = Array.fromList fullDeck
      val nDeck = Array.length deckArr
      val counts = Array.array (9, 0)

      fun catIndex HighCard      = 0
        | catIndex OnePair       = 1
        | catIndex TwoPair       = 2
        | catIndex ThreeOfAKind  = 3
        | catIndex Straight      = 4
        | catIndex Flush         = 5
        | catIndex FullHouse     = 6
        | catIndex FourOfAKind   = 7
        | catIndex StraightFlush = 8

      fun bump c =
        let val i = catIndex c
        in Array.update (counts, i, Array.sub (counts, i) + 1) end

      fun scoreFive (a, b, c, d, e) =
        let
          val five = [ Array.sub (deckArr, a), Array.sub (deckArr, b), Array.sub (deckArr, c)
                     , Array.sub (deckArr, d), Array.sub (deckArr, e) ]
        in bump (categoryOf (evaluate5 five)) end

      fun loopE (a, b, c, d) =
        let fun go e = if e >= nDeck then () else (scoreFive (a, b, c, d, e); go (e + 1))
        in go (d + 1) end
      fun loopD (a, b, c) =
        let fun go d = if d >= nDeck then () else (loopE (a, b, c, d); go (d + 1))
        in go (c + 1) end
      fun loopC (a, b) =
        let fun go c = if c >= nDeck then () else (loopD (a, b, c); go (c + 1))
        in go (b + 1) end
      fun loopB a =
        let fun go b = if b >= nDeck then () else (loopC (a, b); go (b + 1))
        in go (a + 1) end
      fun loopA () =
        let fun go a = if a >= nDeck then () else (loopB a; go (a + 1))
        in go 0 end

      val () = loopA ()

      val total = Array.foldl op+ 0 counts
      val () = checkInt "total hands enumerated = C(52,5)" (2598960, total)
      val () = checkInt "high card hands"       (1302540, Array.sub (counts, 0))
      val () = checkInt "one pair hands"        (1098240, Array.sub (counts, 1))
      val () = checkInt "two pair hands"        (123552,  Array.sub (counts, 2))
      val () = checkInt "three of a kind hands" (54912,   Array.sub (counts, 3))
      val () = checkInt "straight hands"        (10200,   Array.sub (counts, 4))
      val () = checkInt "flush hands"           (5108,    Array.sub (counts, 5))
      val () = checkInt "full house hands"      (3744,    Array.sub (counts, 6))
      val () = checkInt "four of a kind hands"  (624,     Array.sub (counts, 7))
      val () = checkInt "straight flush hands (incl. 4 royal flushes)" (40, Array.sub (counts, 8))

      (* ---------------------------------------------------------- *)
      val () = section "Property: evaluateBest is invariant under reordering the input (sml-check)"
      val rankGen = Check.choose (2, 14)
      val suitGen = Check.elements [Clubs, Diamonds, Hearts, Spades]
      val cardGen = Check.map2 (fn r => fn s => { rank = r, suit = s } : card) rankGen suitGen
      val sevenGen = Check.listOfLen 7 cardGen

      fun rotate [] = []
        | rotate (x :: xs) = xs @ [x]

      val () =
        Harness.check "prop: evaluateBest cards = evaluateBest (rev cards)"
          (case Check.quickCheck
                  (Check.forAll sevenGen showCards
                     (fn cards => compare (evaluateBest cards, evaluateBest (List.rev cards)) = EQUAL)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: evaluateBest cards = evaluateBest (rotate cards)"
          (case Check.quickCheck
                  (Check.forAll sevenGen showCards
                     (fn cards => compare (evaluateBest cards, evaluateBest (rotate cards)) = EQUAL)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = section "Property: beats/ties agree with compare (sml-check)"
      val fiveGen = Check.listOfLen 5 cardGen
      val pairGen = Check.tuple2 (fiveGen, fiveGen)
      fun showPair (h1, h2) = showCards h1 ^ " vs " ^ showCards h2

      val () =
        Harness.check "prop: beats/ties are exactly compare = GREATER/EQUAL, never both beats"
          (case Check.quickCheck
                  (Check.forAll pairGen showPair
                     (fn (h1, h2) =>
                        let val (r1, r2) = (evaluate5 h1, evaluate5 h2)
                        in beats (r1, r2) = (compare (r1, r2) = GREATER)
                           andalso ties (r1, r2) = (compare (r1, r2) = EQUAL)
                           andalso not (beats (r1, r2) andalso beats (r2, r1))
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

    in
      Harness.run ()
    end

  val run = runAll
end
