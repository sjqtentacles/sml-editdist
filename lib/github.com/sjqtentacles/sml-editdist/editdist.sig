(* editdist.sig — string distance metrics. *)

signature EDITDIST =
sig
  exception Mismatch

  val levenshtein            : string * string -> int
  val levenshteinWith        : { ins : int, del : int, sub : int } -> string * string -> int
  val optimalStringAlignment : string * string -> int  (* OSA: adjacent transposition, restricted *)
  val damerauLevenshtein     : string * string -> int  (* true unrestricted Damerau-Levenshtein *)
  val damerau                : string * string -> int  (* alias for optimalStringAlignment *)
  val hamming                : string * string -> int  (* raises Mismatch on length mismatch *)
  val lcsLength              : string * string -> int
  val lcs                    : string * string -> string
  val jaro                   : string * string -> real
  val jaroWinkler            : string * string -> real
  val similarity             : string * string -> real (* 1 - lev/maxlen, in [0,1] *)
  val withinK                : int -> string * string -> bool
end
