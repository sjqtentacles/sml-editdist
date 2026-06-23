# sml-editdist

[![CI](https://github.com/sjqtentacles/sml-editdist/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-editdist/actions/workflows/ci.yml)

String distance metrics for Standard ML — edit distances and similarity scores
for fuzzy matching and spelling correction.

## Metrics

| Function | Algorithm | Time | Description |
|---|---|---|---|
| `levenshtein` | Wagner–Fischer DP | O(mn) | Insert/delete/substitute |
| `damerau` | Optimal string alignment | O(mn) | + transposition of adjacent chars |
| `jaro` | Jaro | O(mn) | Similarity score ∈ [0,1] |
| `jaroWinkler` | Jaro–Winkler | O(mn) | Boosts common prefix |

## API sketch

```sml
EditDist.levenshtein ("kitten", "sitting")    (* 3 *)
EditDist.levenshtein ("", "abc")              (* 3 *)
EditDist.levenshtein ("abc", "abc")           (* 0 *)

EditDist.damerau ("ca", "abc")               (* 2  — swap + insert *)

EditDist.jaro ("MARTHA", "MARHTA")           (* ~0.944 *)
EditDist.jaroWinkler ("MARTHA", "MARHTA")    (* ~0.961 *)

(* Find dictionary words close to a query *)
val hits = List.filter (fn w => EditDist.levenshtein ("recieve", w) <= 2) dict
```

## Known limitations

- `damerau` implements **optimal string alignment** (OSA), not the full
  unrestricted Damerau–Levenshtein distance. OSA does not satisfy the triangle
  inequality; use `levenshtein` when metric properties are required.
- `jaro` / `jaroWinkler` are similarity scores (1.0 = identical); they are not
  distances and do not satisfy the triangle inequality.
- All functions operate on byte strings (not Unicode codepoints); multi-byte
  UTF-8 sequences count as multiple "characters".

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
  editdist.sml     levenshtein, damerau, jaro, jaroWinkler
  editdist.mlb
test/
  test.sml         known-pair assertion suite
```

## License

MIT. See [LICENSE](LICENSE).
