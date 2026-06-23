(* editdist.sig — string distance metrics. *)

signature EDITDIST =
sig
  val levenshtein : string * string -> int
  val damerau : string * string -> int
  val jaro : string * string -> real
  val jaroWinkler : string * string -> real
end
