(* editdist.sml — string distance metrics. *)

structure EditDist :> EDITDIST =
struct
  exception Mismatch

  fun chars s = String.explode s

  (* Shared Wagner-Fischer DP parameterized by per-edit costs. Uses a vector of
     the input characters for O(1) indexing. *)
  fun dpDistance {ins, del, sub} (s, t) =
    let
      val a = Vector.fromList (chars s)
      val b = Vector.fromList (chars t)
      val m = Vector.length a
      val n = Vector.length b
      val dp = Array2.array (m + 1, n + 1, 0)
      fun set (i, j, v) = Array2.update (dp, i, j, v)
      fun get (i, j) = Array2.sub (dp, i, j)
      val () = List.app (fn i => set (i, 0, i * del)) (List.tabulate (m + 1, fn i => i))
      val () = List.app (fn j => set (0, j, j * ins)) (List.tabulate (n + 1, fn j => j))
      val () =
        List.app
          (fn i =>
             List.app
               (fn j =>
                  let
                    val same = Vector.sub (a, i - 1) = Vector.sub (b, j - 1)
                    val cDel = get (i - 1, j) + del
                    val cIns = get (i, j - 1) + ins
                    val cSub = get (i - 1, j - 1) + (if same then 0 else sub)
                  in set (i, j, Int.min (cDel, Int.min (cIns, cSub))) end)
               (List.tabulate (n, fn j => j + 1)))
          (List.tabulate (m, fn i => i + 1))
    in get (m, n) end

  fun levenshtein (s, t) = dpDistance {ins = 1, del = 1, sub = 1} (s, t)
  fun levenshteinWith costs (s, t) = dpDistance costs (s, t)

  (* Optimal string alignment: Levenshtein + adjacent transposition, but each
     substring edited at most once (restricted). Not a true metric. *)
  fun optimalStringAlignment (s, t) =
    let
      val a = Vector.fromList (chars s)
      val b = Vector.fromList (chars t)
      val m = Vector.length a
      val n = Vector.length b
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
                    val cost = if Vector.sub (a, i - 1) = Vector.sub (b, j - 1) then 0 else 1
                    val del = get (i - 1, j) + 1
                    val ins = get (i, j - 1) + 1
                    val sub = get (i - 1, j - 1) + cost
                    val base = Int.min (del, Int.min (ins, sub))
                    val withTrans =
                      if i > 1 andalso j > 1
                         andalso Vector.sub (a, i - 1) = Vector.sub (b, j - 2)
                         andalso Vector.sub (a, i - 2) = Vector.sub (b, j - 1)
                      then Int.min (base, get (i - 2, j - 2) + 1)
                      else base
                  in set (i, j, withTrans) end)
               (List.tabulate (n, fn j => j + 1)))
          (List.tabulate (m, fn i => i + 1))
    in get (m, n) end

  val damerau = optimalStringAlignment

  (* True unrestricted Damerau-Levenshtein over an 8-bit alphabet, using the
     last-occurrence table technique (Lowrance-Wagner). Satisfies the triangle
     inequality. *)
  fun damerauLevenshtein (s, t) =
    let
      val a = Vector.fromList (chars s)
      val b = Vector.fromList (chars t)
      val m = Vector.length a
      val n = Vector.length b
      val maxDist = m + n
      (* H is an (m+2) x (n+2) array with a sentinel border row/col 0. *)
      val h = Array2.array (m + 2, n + 2, 0)
      fun set (i, j, v) = Array2.update (h, i, j, v)
      fun get (i, j) = Array2.sub (h, i, j)
      val () = set (0, 0, maxDist)
      val () =
        List.app (fn i =>
          (set (i + 1, 0, maxDist); set (i + 1, 1, i)))
          (List.tabulate (m + 1, fn i => i))
      val () =
        List.app (fn j =>
          (set (0, j + 1, maxDist); set (1, j + 1, j)))
          (List.tabulate (n + 1, fn j => j))
      (* last row where each alphabet symbol was seen in `a` *)
      val da = Array.array (256, 0)
      val () =
        List.app
          (fn i =>
             let
               val db = ref 0
               val () =
                 List.app
                   (fn j =>
                      let
                        val ai = Vector.sub (a, i - 1)
                        val bj = Vector.sub (b, j - 1)
                        val i1 = Array.sub (da, Char.ord bj)
                        val j1 = !db
                        val cost = if ai = bj then 0 else 1
                        val () = if cost = 0 then db := j else ()
                        val sub = get (i, j) + cost
                        val ins = get (i + 1, j) + 1
                        val del = get (i, j + 1) + 1
                        val trans = get (i1, j1) + (i - i1 - 1) + 1 + (j - j1 - 1)
                        val best = Int.min (sub, Int.min (ins, Int.min (del, trans)))
                      in set (i + 1, j + 1, best) end)
                   (List.tabulate (n, fn j => j + 1))
             in Array.update (da, Char.ord (Vector.sub (a, i - 1)), i) end)
          (List.tabulate (m, fn i => i + 1))
    in get (m + 1, n + 1) end

  fun hamming (s, t) =
    let
      val a = chars s and b = chars t
    in
      if List.length a <> List.length b then raise Mismatch
      else List.foldl (fn ((x, y), acc) => if x = y then acc else acc + 1) 0 (ListPair.zip (a, b))
    end

  (* Longest common subsequence length via DP. *)
  fun lcsTable (s, t) =
    let
      val a = Vector.fromList (chars s)
      val b = Vector.fromList (chars t)
      val m = Vector.length a
      val n = Vector.length b
      val dp = Array2.array (m + 1, n + 1, 0)
      fun set (i, j, v) = Array2.update (dp, i, j, v)
      fun get (i, j) = Array2.sub (dp, i, j)
      val () =
        List.app
          (fn i =>
             List.app
               (fn j =>
                  if Vector.sub (a, i - 1) = Vector.sub (b, j - 1)
                  then set (i, j, get (i - 1, j - 1) + 1)
                  else set (i, j, Int.max (get (i - 1, j), get (i, j - 1))))
               (List.tabulate (n, fn j => j + 1)))
          (List.tabulate (m, fn i => i + 1))
    in (a, b, m, n, get) end

  fun lcsLength (s, t) =
    let val (_, _, m, n, get) = lcsTable (s, t)
    in get (m, n) end

  fun lcs (s, t) =
    let
      val (a, b, m, n, get) = lcsTable (s, t)
      fun back (i, j, acc) =
        if i = 0 orelse j = 0 then acc
        else if Vector.sub (a, i - 1) = Vector.sub (b, j - 1)
             then back (i - 1, j - 1, Vector.sub (a, i - 1) :: acc)
        else if get (i - 1, j) >= get (i, j - 1) then back (i - 1, j, acc)
        else back (i, j - 1, acc)
    in String.implode (back (m, n, [])) end

  fun matches (s, t) =
    let
      val sa = Vector.fromList (chars s)
      val tb = Vector.fromList (chars t)
      val m = Vector.length sa
      val n = Vector.length tb
      val md = Int.max (Int.max (m, n) div 2 - 1, 0)
      val sMatched = Array.array (Int.max (m, 1), false)
      val tMatched = Array.array (Int.max (n, 1), false)
      (* greedy matching pass, marking both arrays *)
      val () =
        List.app
          (fn i =>
             let
               val start = Int.max (0, i - md)
               val end_ = Int.min (i + md + 1, n)
               fun find j =
                 if j >= end_ then ()
                 else if not (Array.sub (tMatched, j))
                         andalso Vector.sub (sa, i) = Vector.sub (tb, j)
                      then (Array.update (sMatched, i, true); Array.update (tMatched, j, true))
                 else find (j + 1)
             in find start end)
          (List.tabulate (m, fn i => i))
      val mCount =
        List.length (List.filter (fn i => Array.sub (sMatched, i)) (List.tabulate (m, fn i => i)))
      (* transposition count: matched chars in s-order vs t-order *)
      val sChars =
        List.map (fn i => Vector.sub (sa, i))
          (List.filter (fn i => Array.sub (sMatched, i)) (List.tabulate (m, fn i => i)))
      val tChars =
        List.map (fn j => Vector.sub (tb, j))
          (List.filter (fn j => Array.sub (tMatched, j)) (List.tabulate (n, fn j => j)))
      val halfTrans =
        List.length (List.filter (fn (x, y) => x <> y) (ListPair.zip (sChars, tChars)))
      val trans = halfTrans div 2
    in { m = m, n = n, mCount = mCount, trans = trans } end

  fun jaro (s, t) =
    let val { m, n, mCount, trans } = matches (s, t)
    in if mCount = 0 then 0.0
       else (real mCount / real m + real mCount / real n + real (mCount - trans) / real mCount) / 3.0 end

  fun jaroWinkler (s, t) =
    let
      val j = jaro (s, t)
      val p = 0.1
      val sa = chars s and tb = chars t
      fun prefixLen (i, sa, tb) =
        if i >= List.length sa orelse i >= List.length tb then i
        else if List.nth (sa, i) = List.nth (tb, i) then prefixLen (i + 1, sa, tb) else i
      val l = Real.min (4.0, real (prefixLen (0, sa, tb)))
    in j + l * p * (1.0 - j) end

  fun similarity (s, t) =
    let val ml = Int.max (size s, size t)
    in if ml = 0 then 1.0 else 1.0 - real (levenshtein (s, t)) / real ml end

  fun withinK k (s, t) = levenshtein (s, t) <= k
end
