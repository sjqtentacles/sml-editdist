# sml-editdist

[![CI](https://github.com/sjqtentacles/sml-editdist/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-editdist/actions/workflows/ci.yml)

String distance metrics for Standard ML — edit distances and similarity scores
for fuzzy matching and spelling correction.

## Metrics

| Function | Algorithm | Time | Description |
|---|---|---|---|
| `levenshtein` | Wagner–Fischer DP | O(mn) | Insert/delete/substitute |
| `levenshteinWith` | Wagner–Fischer DP | O(mn) | Levenshtein with custom `{ins,del,sub}` costs |
| `optimalStringAlignment` | OSA DP | O(mn) | + adjacent transposition (restricted) |
| `damerau` | OSA DP | O(mn) | Alias for `optimalStringAlignment` |
| `damerauLevenshtein` | Lowrance–Wagner DP | O(mn) | True unrestricted Damerau–Levenshtein (a metric) |
| `hamming` | Position compare | O(n) | Substitutions only; raises `Mismatch` on unequal lengths |
| `lcsLength` / `lcs` | LCS DP | O(mn) | Longest common subsequence length / string |
| `jaro` | Jaro | O(mn) | Similarity score ∈ [0,1] |
| `jaroWinkler` | Jaro–Winkler | O(mn) | Boosts common prefix |
| `similarity` | 1 − lev/maxlen | O(mn) | Normalized similarity ∈ [0,1] |
| `withinK` | bounded Levenshtein | O(mn) | `true` iff `levenshtein ≤ k` |

## API sketch

```sml
EditDist.levenshtein ("kitten", "sitting")              (* 3 *)
EditDist.levenshteinWith {ins=1,del=1,sub=2} ("abc","abd") (* 2 *)

EditDist.optimalStringAlignment ("CA", "ABC")           (* 3 *)
EditDist.damerauLevenshtein ("CA", "ABC")               (* 2 — true DL *)
EditDist.damerau ("ab", "ba")                            (* 1 — OSA alias *)

EditDist.hamming ("karolin", "kathrin")                 (* 3 *)
EditDist.lcsLength ("ABCBDAB", "BDCAB")                  (* 4 *)
EditDist.lcs ("ABCBDAB", "BDCAB")                        (* e.g. "BCAB" *)

EditDist.jaro ("MARTHA", "MARHTA")                       (* ~0.944 *)
EditDist.jaroWinkler ("MARTHA", "MARHTA")                (* ~0.961 *)
EditDist.similarity ("kitten", "sitting")                (* ~0.571 *)
EditDist.withinK 3 ("kitten", "sitting")                 (* true *)

(* Find dictionary words close to a query *)
val hits = List.filter (fn w => EditDist.withinK 2 ("recieve", w)) dict
```

## OSA vs Damerau–Levenshtein

`optimalStringAlignment` (aliased as `damerau`) applies the restricted
recurrence: a substring may be edited at most once, so it does **not** satisfy
the triangle inequality. `damerauLevenshtein` uses the Lowrance–Wagner
last-occurrence table for the *unrestricted* distance, which **is** a metric.
They diverge on cases like `("CA","ABC")`: OSA = 3 (CA→A→AB→ABC) while DL = 2
(CA→AC→ABC).

## Known limitations

- `jaro` / `jaroWinkler` / `similarity` are similarity scores (1.0 = identical),
  not distances; they do not satisfy the triangle inequality.
- `damerauLevenshtein` assumes an 8-bit (byte) alphabet internally.
- `damerauLevenshtein` and `lcs` keep a full table, so they need O(mn) memory;
  the other DP functions need only O(min(m,n)).
- All functions operate on byte strings (not Unicode codepoints); multi-byte
  UTF-8 sequences count as multiple "characters".

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
runs the edit-distance variants, LCS, and the Jaro/Jaro-Winkler similarity
family over a few representative string pairs (output is byte-identical under
MLton and Poly/ML):

```
Edit distance demo
  levenshtein(kitten,sitting) = 3
  levenshtein(flaw,lawn) = 2
  levenshtein(gumbo,gambol) = 2
  levenshteinWith {ins=1,del=1,sub=2} (kitten,sitting) = 5
  optimalStringAlignment (ca,abc) = 3
  damerauLevenshtein (ca,abc)     = 2
  hamming (karolin,kathrin) = 3
  lcsLength (ABCBDAB,BDCABA) = 4
  lcs (ABCBDAB,BDCABA)        = BCBA
  jaro (martha,marhta)        = 0.9444
  jaroWinkler (martha,marhta) = 0.9611
  similarity (kitten,sitting) = 0.5714
  withinK 2 (kitten,sitting) = false
  withinK 3 (kitten,sitting) = true
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-editdist
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-editdist/editdist.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-editdist/
  editdist.sig     EDITDIST signature
  editdist.sml     levenshtein(+costs), OSA/damerau, damerauLevenshtein,
                   hamming, lcs, jaro, jaroWinkler, similarity, withinK
  editdist.mlb
test/
  test.sml         known-pair assertion suite
```

## License

MIT. See [LICENSE](LICENSE).
