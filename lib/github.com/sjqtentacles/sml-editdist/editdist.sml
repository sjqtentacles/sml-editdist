(* editdist.sml *)

structure EditDist :> EDITDIST =
struct
  fun chars s = String.explode s

  fun levenshtein (s, t) =
    let
      val a = chars s
      val b = chars t
      val m = List.length a
      val n = List.length b
      val dp = Array2.array (m + 1, n + 1, 0)
      fun set (i, j, v) = Array2.update (dp, i, j, v)
      fun get (i, j) = Array2.sub (dp, i, j)
      val () = List.app (fn i => set (i, 0, i)) (List.tabulate (m + 1, fn i => i))
      val () = List.app (fn j => set (0, j, j)) (List.tabulate (n + 1, fn j => j))
      val () =
        List.app
          (fn i =>
             List.app
               (fn j =>
                  let
                    val cost = if List.nth (a, i - 1) = List.nth (b, j - 1) then 0 else 1
                    val del = get (i - 1, j) + 1
                    val ins = get (i, j - 1) + 1
                    val sub = get (i - 1, j - 1) + cost
                  in set (i, j, Int.min (del, Int.min (ins, sub))) end)
               (List.tabulate (n, fn j => j + 1)))
          (List.tabulate (m, fn i => i + 1))
    in get (m, n) end

  fun damerau (s, t) =
    let
      val a = chars s
      val b = chars t
      val m = List.length a
      val n = List.length b
      val dp = Array2.array (m + 1, n + 1, 0)
      fun set (i, j, v) = Array2.update (dp, i, j, v)
      fun get (i, j) = Array2.sub (dp, i, j)
      val () = List.app (fn i => set (i, 0, i)) (List.tabulate (m + 1, fn i => i))
      val () = List.app (fn j => set (0, j, j)) (List.tabulate (n + 1, fn j => j))
      val () =
        List.app
          (fn i =>
             List.app
               (fn j =>
                  let
                    val cost = if List.nth (a, i - 1) = List.nth (b, j - 1) then 0 else 1
                    val del = get (i - 1, j) + 1
                    val ins = get (i, j - 1) + 1
                    val sub = get (i - 1, j - 1) + cost
                    val trans =
                      if i > 1 andalso j > 1
                         andalso List.nth (a, i - 1) = List.nth (b, j - 2)
                         andalso List.nth (a, i - 2) = List.nth (b, j - 1)
                      then get (i - 2, j - 2) + 1 else 999999
                  in set (i, j, Int.min (del, Int.min (ins, Int.min (sub, trans)))) end)
               (List.tabulate (n, fn j => j + 1)))
          (List.tabulate (m, fn i => i + 1))
    in get (m, n) end

  fun matches (s, t) =
    let
      val sa = chars s
      val tb = chars t
      val m = List.length sa
      val n = List.length tb
      val md = Int.max (m, n) div 2 - 1
      fun scan i =
        let
          val start = Int.max (0, i - md)
          val end_ = Int.min (i + md + 1, n)
          fun find j =
            if j >= end_ then NONE
            else if List.nth (sa, i) = List.nth (tb, j) then SOME j else find (j + 1)
        in find start end
      val ms = List.tabulate (m, fn i => scan i)
      val mt = Array.array (n, false)
      val () = List.app (fn j => case j of SOME k => Array.update (mt, k, true) | NONE => ()) ms
      val mCount = List.length (List.filter (fn x => x <> NONE) ms)
      val tCount = List.length (List.tabulate (n, fn j => j))
      val tMatch = List.length (List.tabulate (n, fn j => j))
      val tMatched = List.length (List.filter (fn j => Array.sub (mt, j)) (List.tabulate (n, fn j => j)))
      val trans =
        let
          val ks = List.mapPartial (fn x => x) ms
          fun countTrans (i, acc) =
            if i >= List.length ks then acc
            else if List.nth (ks, i) <> i then countTrans (i + 1, acc + 1) else countTrans (i + 1, acc)
        in countTrans (0, 0) div 2 end
    in { m = m, n = n, mCount = mCount, tMatched = tMatched, trans = trans } end

  fun jaro (s, t) =
    let val { m, n, mCount, tMatched, trans } = matches (s, t)
    in if mCount = 0 then 0.0
       else (real mCount / real m + real mCount / real n + real (mCount - trans) / real mCount) / 3.0 end

  fun jaroWinkler (s, t) =
    let
      val j = jaro (s, t)
      val p = 0.1
      fun prefixLen (i, sa, tb) =
        if i >= List.length sa orelse i >= List.length tb then i
        else if List.nth (sa, i) = List.nth (tb, i) then prefixLen (i + 1, sa, tb) else i
      val l = Real.min (4.0, real (prefixLen (0, chars s, chars t)))
    in j + l * p * (1.0 - j) end
end
