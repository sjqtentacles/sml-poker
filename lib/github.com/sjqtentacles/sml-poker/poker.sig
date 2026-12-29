(* poker.sig

   A 5/6/7-card poker hand evaluator for standard 52-card Texas Hold'em-style
   usage, in pure Standard ML.

   Cards have a rank 2..14 (Jack=11, Queen=12, King=13, Ace=14; Ace is high
   by default but straight detection is low-straight-aware: A-2-3-4-5, the
   "wheel", is recognised as a 5-high straight) and one of four suits.

   `evaluate5` scores exactly five cards. `evaluateBest` takes 5, 6, or 7
   cards (the natural Hold'em shape: 2 hole + up to 5 board cards) and
   returns the rank of the best 5-card hand contained within them. Both
   produce a `handRank` — a hand category plus a tie-breaking kicker list —
   that totally orders under `compare`, so any two hands (from the same or
   different card counts) can be compared directly to decide a winner.

   No FFI, threads, clock, or randomness: `evaluate5`/`evaluateBest`/`compare`
   are pure functions of their card-list arguments and always agree between
   MLton and Poly/ML. Where a seed is needed (e.g. shuffling a deck for a
   demo), it must be passed in explicitly (see examples/demo.sml, which
   vendors sml-prng). *)

signature POKER =
sig
  datatype suit = Clubs | Diamonds | Hearts | Spades

  (* rank is an int in [2, 14]; 11=Jack, 12=Queen, 13=King, 14=Ace. *)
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

  (* Raised by evaluate5/evaluateBest on a wrong card count, and by
     evaluate5/evaluateBest/mkCard/rankToString/cardToString on a rank
     outside [2,14] (`card` is a plain record, so one can be built without
     mkCard). *)
  exception InvalidHand of string

  (* ---- Card construction / rendering ---- *)

  (* mkCard (rank, suit): raises InvalidHand if rank is outside [2,14]. *)
  val mkCard : int * suit -> card

  val suitToChar   : suit -> char           (* Clubs -> #"C", etc. *)
  val suitOfChar   : char -> suit option
  val rankToString : int -> string          (* 2..9 digits, "T","J","Q","K","A" *)
  val rankOfString : string -> int option

  (* Two-character notation, e.g. "AS" (ace of spades), "TD" (ten of
     diamonds), "9H" (nine of hearts). Case-insensitive on parse. *)
  val cardToString   : card -> string
  val cardFromString : string -> card option

  (* All 52 cards of a standard deck, in a fixed canonical order
     (suit-major: Clubs 2..A, Diamonds 2..A, Hearts 2..A, Spades 2..A). *)
  val fullDeck : card list

  (* ---- Evaluation ---- *)

  (* The comparable value of a scored hand: its category plus a list of
     tie-breaking ranks (most significant first), whose exact shape depends
     on the category (documented in poker.sml). *)
  type handRank

  val categoryOf   : handRank -> category
  val categoryName : category -> string

  (* The tie-breaking rank list (most significant first) behind a handRank,
     e.g. FullHouse "kings full of twos" -> [13, 2]. Shape depends on the
     category; documented in poker.sml. *)
  val kickersOf : handRank -> int list

  (* Scores exactly 5 cards. Raises InvalidHand if the list length is not 5
     or a rank is outside [2,14]. *)
  val evaluate5 : card list -> handRank

  (* Scores the best 5-card hand out of 5, 6, or 7 given cards. Raises
     InvalidHand if the list length is outside [5,7] or a rank is outside
     [2,14]. *)
  val evaluateBest : card list -> handRank

  (* A total order on handRank: GREATER means the first hand wins. *)
  val compare : handRank * handRank -> order

  (* Convenience wrappers over compare. *)
  val beats : handRank * handRank -> bool   (* strictly better *)
  val ties  : handRank * handRank -> bool

  (* Choose all k-element sublists of a list, preserving relative order.
     General-purpose combinatorial helper used internally by evaluateBest
     (k in {5,6,7} choose 5); exposed because it is independently useful. *)
  val combinations : int -> 'a list -> 'a list list
end
