(* poker.sml - 5/6/7-card poker hand evaluator.

   A `handRank` is represented internally as a hand `category` paired with a
   tie-breaking `int list` of ranks, most significant first. The shape of
   the kicker list depends on the category:

     StraightFlush / Straight  -> [highCardOfStraight]     (5 for the wheel)
     FourOfAKind               -> [quadRank, kicker]
     FullHouse                 -> [tripsRank, pairRank]
     Flush / HighCard          -> [r1,r2,r3,r4,r5]  (all 5 ranks, descending)
     ThreeOfAKind               -> [tripsRank, kicker1, kicker2]
     TwoPair                    -> [highPairRank, lowPairRank, kicker]
     OnePair                    -> [pairRank, kicker1, kicker2, kicker3]

   `compare` orders by category first (via a fixed 0..8 category rank) and
   only falls through to a lexicographic comparison of the kicker lists when
   both hands share a category, so e.g. any straight beats any
   three-of-a-kind regardless of the straight's numerically-smaller kicker
   (a wheel's kicker is 5, less than a trips' kicker of, say, 8). *)

structure Poker :> POKER =
struct

  datatype suit = Clubs | Diamonds | Hearts | Spades

  type card = { rank : int, suit : suit }

  datatype category =
      HighCard
    | OnePair
    | TwoPair
    | ThreeOfAKind
    | Straight
    | Flush
    | FullHouse
    | FourOfAKind
    | StraightFlush

  exception InvalidHand of string

  (* ---------------------------------------------------------------- *)
  (* small local list helpers (kept dependency-free / Basis-only) *)

  (* stable insertion sort; cmp x y means "x may be placed at or before y" *)
  fun insert cmp x [] = [x]
    | insert cmp x (y :: ys) = if cmp (x, y) then x :: y :: ys else y :: insert cmp x ys

  fun isort cmp [] = []
    | isort cmp (x :: xs) = insert cmp x (isort cmp xs)

  fun descInt (a : int, b : int) = a >= b

  (* remove consecutive duplicates from an already-sorted list *)
  fun dedupeAdjacent [] = []
    | dedupeAdjacent [x] = [x]
    | dedupeAdjacent (x :: y :: rest) =
        if x = y then dedupeAdjacent (y :: rest) else x :: dedupeAdjacent (y :: rest)

  (* ---------------------------------------------------------------- *)
  (* card construction / rendering *)

  fun checkRank r =
    if r < 2 orelse r > 14 then raise InvalidHand ("rank out of range [2,14]: " ^ Int.toString r)
    else ()

  fun mkCard (r : int, s : suit) : card = (checkRank r; { rank = r, suit = s })

  fun suitToChar Clubs = #"C"
    | suitToChar Diamonds = #"D"
    | suitToChar Hearts = #"H"
    | suitToChar Spades = #"S"

  fun suitOfChar c =
    case Char.toUpper c of
        #"C" => SOME Clubs
      | #"D" => SOME Diamonds
      | #"H" => SOME Hearts
      | #"S" => SOME Spades
      | _ => NONE

  fun rankToString r =
    if r >= 2 andalso r <= 9 then Int.toString r
    else if r = 10 then "T"
    else if r = 11 then "J"
    else if r = 12 then "Q"
    else if r = 13 then "K"
    else if r = 14 then "A"
    else raise InvalidHand ("rank out of range [2,14]: " ^ Int.toString r)

  fun rankOfString s =
    if String.size s <> 1 then NONE
    else
      let val c = Char.toUpper (String.sub (s, 0))
      in
        if c >= #"2" andalso c <= #"9" then SOME (Char.ord c - Char.ord #"0")
        else case c of
                 #"T" => SOME 10
               | #"J" => SOME 11
               | #"Q" => SOME 12
               | #"K" => SOME 13
               | #"A" => SOME 14
               | _ => NONE
      end

  fun cardToString (c : card) = rankToString (#rank c) ^ str (suitToChar (#suit c))

  fun cardFromString s =
    if String.size s <> 2 then NONE
    else
      case (rankOfString (String.substring (s, 0, 1)), suitOfChar (String.sub (s, 1))) of
          (SOME r, SOME su) => SOME (mkCard (r, su))
        | _ => NONE

  val fullDeck : card list =
    List.concat
      (map (fn su => map (fn r => mkCard (r, su)) (List.tabulate (13, fn i => i + 2)))
           [Clubs, Diamonds, Hearts, Spades])

  (* ---------------------------------------------------------------- *)
  (* evaluation *)

  type handRank = category * int list

  fun categoryOf ((c, _) : handRank) = c
  fun kickersOf ((_, ks) : handRank) = ks

  fun categoryName HighCard = "High Card"
    | categoryName OnePair = "Pair"
    | categoryName TwoPair = "Two Pair"
    | categoryName ThreeOfAKind = "Three of a Kind"
    | categoryName Straight = "Straight"
    | categoryName Flush = "Flush"
    | categoryName FullHouse = "Full House"
    | categoryName FourOfAKind = "Four of a Kind"
    | categoryName StraightFlush = "Straight Flush"

  fun categoryRank HighCard = 0
    | categoryRank OnePair = 1
    | categoryRank TwoPair = 2
    | categoryRank ThreeOfAKind = 3
    | categoryRank Straight = 4
    | categoryRank Flush = 5
    | categoryRank FullHouse = 6
    | categoryRank FourOfAKind = 7
    | categoryRank StraightFlush = 8

  fun countRanks (cards : card list) =
    let
      val arr = Array.array (15, 0)
      val () = List.app (fn c => Array.update (arr, #rank c, Array.sub (arr, #rank c) + 1)) cards
    in arr end

  (* (rank, count) pairs for every rank present, in no particular order *)
  fun groupsOf arr =
    let
      fun go r acc =
        if r < 2 then acc
        else if Array.sub (arr, r) > 0 then go (r - 1) ((r, Array.sub (arr, r)) :: acc)
        else go (r - 1) acc
    in go 14 [] end

  (* sort groups by count descending, then by rank descending *)
  fun groupBefore ((r1, c1) : int * int, (r2, c2) : int * int) =
    if c1 <> c2 then c1 > c2 else r1 > r2

  fun evaluate5 (cards : card list) : handRank =
    case cards of
        [c1, c2, c3, c4, c5] =>
          let
            val () = List.app (fn c => checkRank (#rank c)) cards
            val firstSuit = #suit c1
            val isFlush =
              #suit c2 = firstSuit andalso #suit c3 = firstSuit
              andalso #suit c4 = firstSuit andalso #suit c5 = firstSuit

            val ranksDesc = isort descInt (map #rank cards)
            val distinctDesc = dedupeAdjacent ranksDesc

            val arr = countRanks cards
            val groups = isort groupBefore (groupsOf arr)

            val isWheel = distinctDesc = [14, 5, 4, 3, 2]
            val isStraight =
              length distinctDesc = 5
              andalso (isWheel orelse (hd distinctDesc - List.last distinctDesc = 4))
            val straightHigh = if isWheel then 5 else hd distinctDesc
          in
            case groups of
                [(r4, 4), (r1, _)] => (FourOfAKind, [r4, r1])
              | [(r3, 3), (r2, 2)] => (FullHouse, [r3, r2])
              | _ =>
                  if isFlush andalso isStraight then (StraightFlush, [straightHigh])
                  else if isFlush then (Flush, ranksDesc)
                  else if isStraight then (Straight, [straightHigh])
                  else
                    case groups of
                        (r3, 3) :: rest => (ThreeOfAKind, r3 :: map #1 rest)
                      | (rp1, 2) :: (rp2, 2) :: (rk, 1) :: [] => (TwoPair, [rp1, rp2, rk])
                      | (rp, 2) :: rest => (OnePair, rp :: map #1 rest)
                      | _ => (HighCard, ranksDesc)
          end
      | _ => raise InvalidHand ("evaluate5 requires exactly 5 cards, got " ^ Int.toString (length cards))

  fun compareIntList ([], []) = EQUAL
    | compareIntList ([], _) = LESS
    | compareIntList (_, []) = GREATER
    | compareIntList (x :: xs, y :: ys) =
        if x < y then LESS else if x > y then GREATER else compareIntList (xs, ys)

  fun compare ((c1, k1) : handRank, (c2, k2) : handRank) =
    if categoryRank c1 <> categoryRank c2
    then Int.compare (categoryRank c1, categoryRank c2)
    else compareIntList (k1, k2)

  fun beats (a, b) = compare (a, b) = GREATER
  fun ties (a, b) = compare (a, b) = EQUAL

  fun combinations 0 _ = [[]]
    | combinations _ [] = []
    | combinations k (x :: xs) = map (fn c => x :: c) (combinations (k - 1) xs) @ combinations k xs

  fun evaluateBest (cards : card list) : handRank =
    let
      val n = length cards
      val () =
        if n < 5 orelse n > 7
        then raise InvalidHand ("evaluateBest requires 5-7 cards, got " ^ Int.toString n)
        else ()
      val scored = map evaluate5 (combinations 5 cards)
    in
      case scored of
          first :: rest =>
            List.foldl (fn (h, best) => if compare (h, best) = GREATER then h else best) first rest
        | [] => raise InvalidHand "evaluateBest: no 5-card combinations (unreachable)"
    end

end
