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
  in Harness.run () end
end
