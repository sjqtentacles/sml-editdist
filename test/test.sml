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

    val () = section "Damerau reference pairs"
    val () = checkInt "ab->ba" (1, E.damerau ("ab", "ba"))

    val () = section "Jaro-Winkler"
    val () = checkRealTol 1E~3 "Martha/Marhta" (0.961, E.jaroWinkler ("Martha", "Marhta"))
    val () = checkReal "identical=1" (1.0, E.jaro ("foo", "foo"))
  in Harness.run () end
end
