structure Tests =
struct
  open Harness
  structure E = EditDist
  fun run () =
  let
    val () = section "Levenshtein reference pairs"
    val () = checkInt "kitten->sitting" (3, E.levenshtein ("kitten", "sitting"))
    val () = checkInt "empty" (0, E.levenshtein ("", ""))
    val () = checkInt "abc->abc" (0, E.levenshtein ("abc", "abc"))
    val () = checkInt "abc->" (3, E.levenshtein ("abc", ""))
    val () = checkInt "flaw->lawn" (2, E.levenshtein ("flaw", "lawn"))

    val () = section "levenshteinWith costs"
    val () = checkInt "sub costs 2 -> abc/abd = 2" (2, E.levenshteinWith {ins=1,del=1,sub=2} ("abc", "abd"))
    val () = checkInt "sub costs 1 -> abc/abd = 1" (1, E.levenshteinWith {ins=1,del=1,sub=1} ("abc", "abd"))
    val () = checkInt "expensive ins -> ''/abc = 6" (6, E.levenshteinWith {ins=2,del=1,sub=1} ("", "abc"))

    val () = section "OSA vs Damerau-Levenshtein"
    val () = checkInt "OSA ab->ba = 1" (1, E.optimalStringAlignment ("ab", "ba"))
    val () = checkInt "damerau alias = OSA" (1, E.damerau ("ab", "ba"))
    val () = checkInt "OSA CA->ABC = 3" (3, E.optimalStringAlignment ("CA", "ABC"))
    val () = checkInt "DL CA->ABC = 2" (2, E.damerauLevenshtein ("CA", "ABC"))
    val () = checkInt "DL ab->ba = 1" (1, E.damerauLevenshtein ("ab", "ba"))
    val () = checkInt "DL kitten->sitting = 3" (3, E.damerauLevenshtein ("kitten", "sitting"))
    val () = checkInt "DL identical = 0" (0, E.damerauLevenshtein ("abc", "abc"))

    val () = section "Hamming"
    val () = checkInt "karolin/kathrin = 3" (3, E.hamming ("karolin", "kathrin"))
    val () = checkInt "1011101/1001001 = 2" (2, E.hamming ("1011101", "1001001"))
    val () = checkRaises "length mismatch raises" (fn () => E.hamming ("ab", "abc"))

    val () = section "LCS"
    val () = checkInt "lcsLength ABCBDAB/BDCAB = 4" (4, E.lcsLength ("ABCBDAB", "BDCAB"))
    val () = checkInt "lcs length matches" (4, size (E.lcs ("ABCBDAB", "BDCAB")))
    val () = checkInt "lcs empty" (0, E.lcsLength ("", "abc"))
    val () = checkString "lcs of identical" ("abc", E.lcs ("abc", "abc"))

    val () = section "similarity / withinK"
    val () = checkReal "similarity identical = 1" (1.0, E.similarity ("abc", "abc"))
    val () = checkReal "similarity empties = 1" (1.0, E.similarity ("", ""))
    val () = checkRealTol 1E~6 "similarity kitten/sitting" (1.0 - 3.0/7.0, E.similarity ("kitten", "sitting"))
    val () = checkBool "withinK 2 false" (false, E.withinK 2 ("kitten", "sitting"))
    val () = checkBool "withinK 3 true" (true, E.withinK 3 ("kitten", "sitting"))

    val () = section "Jaro-Winkler"
    val () = checkRealTol 1E~3 "Martha/Marhta" (0.961, E.jaroWinkler ("Martha", "Marhta"))
    val () = checkRealTol 1E~3 "jaro Martha/Marhta" (0.944, E.jaro ("Martha", "Marhta"))
    val () = checkReal "identical=1" (1.0, E.jaro ("foo", "foo"))
    val () = checkReal "jaro of two empties = 1" (1.0, E.jaro ("", ""))
    val () = checkReal "jaroWinkler of two empties = 1" (1.0, E.jaroWinkler ("", ""))
    val () = checkReal "jaro abc/empty = 0" (0.0, E.jaro ("abc", ""))
    val () = checkReal "jaro empty/abc = 0" (0.0, E.jaro ("", "abc"))
    val () = checkReal "jaroWinkler abc/empty = 0" (0.0, E.jaroWinkler ("abc", ""))

    val () = section "distance-only functions agree with the plain recurrences"
    (* every string of length 0..3 over {a,b,c} *)
    val words =
      let fun next ws = List.concat (List.map (fn w => [w ^ "a", w ^ "b", w ^ "c"]) ws)
          val w1 = next [""] val w2 = next w1
      in "" :: w1 @ w2 @ next w2 end
    fun chr (s, i) = String.sub (s, i)
    (* distance of the first i chars of s from the first j of t *)
    fun lev (c as {ins, del, sub}) (s, t) =
      let
        fun d (0, j) = j * ins
          | d (i, 0) = i * del
          | d (i, j) =
              Int.min (Int.min (d (i - 1, j) + del, d (i, j - 1) + ins),
                       d (i - 1, j - 1)
                       + (if chr (s, i - 1) = chr (t, j - 1) then 0 else sub))
      in d (size s, size t) end
    fun osa (s, t) =
      let
        fun d (0, j) = j
          | d (i, 0) = i
          | d (i, j) =
              let
                val base =
                  Int.min (Int.min (d (i - 1, j) + 1, d (i, j - 1) + 1),
                           d (i - 1, j - 1)
                           + (if chr (s, i - 1) = chr (t, j - 1) then 0 else 1))
              in
                if i > 1 andalso j > 1 andalso chr (s, i - 1) = chr (t, j - 2)
                   andalso chr (s, i - 2) = chr (t, j - 1)
                then Int.min (base, d (i - 2, j - 2) + 1) else base
              end
      in d (size s, size t) end
    fun agree f g =
      List.all (fn s => List.all (fn t => f (s, t) = g (s, t)) words) words
    val unit = {ins=1, del=1, sub=1}
    val skewed = {ins=2, del=3, sub=4}
    val () = check "levenshtein" (agree E.levenshtein (lev unit))
    val () = check "levenshteinWith {ins=2,del=3,sub=4}"
               (agree (E.levenshteinWith skewed) (lev skewed))
    val () = check "optimalStringAlignment" (agree E.optimalStringAlignment osa)
    val () = check "lcsLength = size of lcs" (agree E.lcsLength (size o E.lcs))
    val () = checkInt "expensive del -> abc/'' = 6"
               (6, E.levenshteinWith {ins=1,del=2,sub=1} ("abc", ""))
  in Harness.run () end
end
