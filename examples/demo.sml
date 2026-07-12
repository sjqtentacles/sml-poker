(* demo.sml - deals a deterministic 3-handed Texas Hold'em showdown from a
   seeded shuffle (sml-prng's SplitMix64, demo-only dependency; the library
   itself takes no randomness at all) and scores each player's best 5-card
   hand out of their 2 hole cards + the 5-card board. Deterministic:
   identical output on every run and on both compilers. *)

structure P = Poker
structure R = Prng.SplitMix64

val seed = R.seed 0wx5EED1234ABCD5678
val (shuffled, _) = R.shuffle P.fullDeck seed

fun showCards cs = String.concatWith " " (map P.cardToString cs)
fun showHand hr =
  P.categoryName (P.categoryOf hr) ^ " ["
  ^ String.concatWith "," (map Int.toString (P.kickersOf hr)) ^ "]"

val p1hole = List.take (shuffled, 2)
val rest1  = List.drop (shuffled, 2)
val p2hole = List.take (rest1, 2)
val rest2  = List.drop (rest1, 2)
val p3hole = List.take (rest2, 2)
val rest3  = List.drop (rest2, 2)
val board  = List.take (rest3, 5)

val () = print "sml-poker demo: 3-handed Texas Hold'em showdown\n"
val () = print "Deterministic seed 0wx5EED1234ABCD5678 (SplitMix64 shuffle)\n\n"
val () = print ("Board: " ^ showCards board ^ "\n\n")

fun evalPlayer (name, hole) =
  let val hr = P.evaluateBest (hole @ board)
  in
    print (name ^ " hole: " ^ showCards hole ^ "  ->  " ^ showHand hr ^ "\n");
    (name, hr)
  end

val results = map evalPlayer [("Player 1", p1hole), ("Player 2", p2hole), ("Player 3", p3hole)]

val winner =
  List.foldl (fn (cur, best) => if P.beats (#2 cur, #2 best) then cur else best)
             (hd results) (tl results)

val () = print ("\n" ^ #1 winner ^ " wins with " ^ showHand (#2 winner) ^ "\n")

(* A few hand-picked hands, to show evaluate5 and compare/beats/ties directly. *)
val () = print "\nA few fixed hands, scored directly with evaluate5:\n"

fun cardOf s = valOf (P.cardFromString s)
fun handOf ss = map cardOf ss

val royalFlush = P.evaluate5 (handOf ["AS","KS","QS","JS","TS"])
val quadSevens = P.evaluate5 (handOf ["7C","7D","7H","7S","2C"])
val wheel      = P.evaluate5 (handOf ["5C","4D","3H","2S","AC"])

val () = print ("  A-S K-S Q-S J-S T-S  ->  " ^ showHand royalFlush ^ "\n")
val () = print ("  7-C 7-D 7-H 7-S 2-C  ->  " ^ showHand quadSevens ^ "\n")
val () = print ("  5-C 4-D 3-H 2-S A-C  ->  " ^ showHand wheel ^ " (the wheel: ace plays low)\n")
val () = print ("  royal flush beats quads: " ^ Bool.toString (P.beats (royalFlush, quadSevens)) ^ "\n")
val () = print ("  wheel beats quads: " ^ Bool.toString (P.beats (wheel, quadSevens)) ^ "\n")
