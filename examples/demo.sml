(* demo.sml - string distance metrics: edit-distance variants, LCS, and the
   Jaro/Jaro-Winkler similarity family. Deterministic: identical output on
   every run and both compilers. *)

structure ED = EditDist

fun fmtR n r =
  let val r = if Real.== (r, 0.0) then 0.0 else r
  in Real.fmt (StringCvt.FIX (SOME n)) r end

val () = print "Edit distance demo\n"

val pairs = [("kitten", "sitting"), ("flaw", "lawn"), ("gumbo", "gambol")]
val () =
  List.app
    (fn (s, t) =>
      print ("  levenshtein(" ^ s ^ "," ^ t ^ ") = "
             ^ Int.toString (ED.levenshtein (s, t)) ^ "\n"))
    pairs

val () = print ("  levenshteinWith {ins=1,del=1,sub=2} (kitten,sitting) = "
                ^ Int.toString (ED.levenshteinWith {ins = 1, del = 1, sub = 2}
                                                     ("kitten", "sitting"))
                ^ "\n")

val () = print ("  optimalStringAlignment (ca,abc) = "
                ^ Int.toString (ED.optimalStringAlignment ("ca", "abc")) ^ "\n")
val () = print ("  damerauLevenshtein (ca,abc)     = "
                ^ Int.toString (ED.damerauLevenshtein ("ca", "abc")) ^ "\n")

val () = print ("  hamming (karolin,kathrin) = "
                ^ Int.toString (ED.hamming ("karolin", "kathrin")) ^ "\n")

val () = print ("  lcsLength (ABCBDAB,BDCABA) = "
                ^ Int.toString (ED.lcsLength ("ABCBDAB", "BDCABA")) ^ "\n")
val () = print ("  lcs (ABCBDAB,BDCABA)        = " ^ ED.lcs ("ABCBDAB", "BDCABA") ^ "\n")

val () = print ("  jaro (martha,marhta)        = " ^ fmtR 4 (ED.jaro ("martha", "marhta")) ^ "\n")
val () = print ("  jaroWinkler (martha,marhta) = " ^ fmtR 4 (ED.jaroWinkler ("martha", "marhta")) ^ "\n")
val () = print ("  similarity (kitten,sitting) = " ^ fmtR 4 (ED.similarity ("kitten", "sitting")) ^ "\n")

val () = print ("  withinK 2 (kitten,sitting) = " ^ Bool.toString (ED.withinK 2 ("kitten", "sitting")) ^ "\n")
val () = print ("  withinK 3 (kitten,sitting) = " ^ Bool.toString (ED.withinK 3 ("kitten", "sitting")) ^ "\n")
