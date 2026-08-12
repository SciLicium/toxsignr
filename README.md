# toxsignr

R client for [TOXsIgN](https://toxsign.com), the toxicogenomics signature
repository.

```r
# install.packages("remotes")
remotes::install_github("SciLicium/toxsignr")
```

## Quick start

Reads work without a token — most of the repository is public.

```r
library(toxsignr)

tsx_signature_facets()$species            # what you can filter on
tsx_search_signatures(q = "doxorubicin", has_deg = TRUE, limit = 20)
tsx_signature("TSS463956")
```

Everything returns a tibble (which *is* a data frame), so `dplyr` and `ggplot2`
work directly.

## The flagship call: connectivity mapping

Submit your own differentially expressed genes and get back the repository
signatures that move the same way — or the opposite way, which is usually the
interesting direction.

```r
hits <- tsx_compare(deg = "my_deseq2_results.tsv", top_n = 50)
hits[, c("tsx_id", "chemical", "species_name", "score", "pvalue")]
```

`deg` takes a data frame or a path to a delimited file. Gene and direction
columns are detected automatically — `symbol`/`gene_symbol`/`entrez_id` for the
gene, and `direction`/`regulation` or the sign of `log2FoldChange` (DESeq2),
`logFC` (edgeR, limma) for the direction. When detection fails you get an error
naming both the columns found and the ones expected, never a silent guess.

Vectors work too:

```r
hits <- tsx_compare(up = c("TP53", "CDKN1A", "BAX"), down = c("CCNB1", "AURKA"))
```

`score` is signed and in `[-1, 1]`; negative means anti-correlated. Rows arrive
in the server's ranking (p-value, then score, then concordant overlap) — don't
re-sort if you want that order.

### Read the header

Printing a comparison shows what the server said about your query:

```
TOXsIgN compare — 1000 candidates scored, 25 returned
query: 463 UP / 391 DOWN resolved, 37 unresolved, capped
# A tibble: 25 × 19
...
```

Two things there matter:

* **unresolved** — identifiers that matched no gene and were dropped from
  scoring
* **capped** — the ranking covers the top 1000 pre-ranked candidates, not the
  whole repository. This fires for nearly every real query.

Both also raise classed warnings, so a pipeline can escalate them:

```r
withCallingHandlers(
  tsx_compare(deg = deg),
  toxsign_capped_results = function(w) stop("need an exhaustive ranking")
)
```

Or fail fast on unresolved genes with `tsx_compare(..., on_unresolved = "error")`.
`tsx_query_summary(hits)` returns the whole summary as a list.

## Downloading a signature

```r
files <- tsx_signature_files("TSS463956")
files$up          # entrez_id, symbol
files$expression  # entrez_id, symbol, log2fc, pvalue, padj
```

`symbol` is usually `NA` here: these tibbles come from the files, which hold
only Entrez ids. `tsx_signature_entities()` fills it from the server's gene
table — use that when you want names.

Archives are cached on disk (`tsx_cache_info()`, `tsx_cache_clear()`). A
signature with no files on the server returns **empty tibbles with the right
columns**, not an error — check `nrow()`, not membership.

## Authentication

A token is only needed to reach your own non-public projects. Generate one under
**Settings → API keys** in the web app, then:

```r
Sys.setenv(TOXSIGN_API_KEY = "tsx_...")
tsx_whoami()          # NULL when anonymous
```

Resolution order is the explicit argument, then `TOXSIGN_API_KEY`, then a config
file profile, then anonymous. To store a token for reuse (written mode 0600):

```r
tsx_save_token("tsx_...", base_url = "https://dev-api.toxsign.com", profile = "prod")
```

Point at another instance with `TOXSIGN_BASE_URL` or
`tsx_client(base_url = )` — give the host only, `/api/v1` is appended for you.

### When a key stops working

Authentication errors carry the server's reason in `$auth_code`
(`invalid_token`, `malformed_key`, `key_revoked`, `key_expired`,
`key_retired`, `account_disabled`).

One of them has its own condition class, because it is the one users cannot
debug:

```r
tryCatch(
  tsx_whoami(),
  toxsign_key_retired = function(e) {
    # The server's key secret was rotated, so every key issued before it is
    # dead. Retrying or re-copying the token will never help — generate a new
    # one in the web app.
  }
)
```

It inherits `toxsign_auth`, so existing handlers keep working unchanged.

## Three things that surprise people

**`has_deg` defaults to FALSE**, matching the API — signatures with no
differentially expressed genes are *included*. Pass `has_deg = TRUE` to exclude
them.

**`tsx_search_signatures(q = )` does not search gene symbols.** It matches the
signature name and tsx_id. For "which signatures involve TP53" use
`tsx_signatures_by_gene(symbol = "TP53", tax_id = 9606)` or `tsx_search("TP53")`.

**Numeric Entrez ids are safe to pass.** They are formatted without scientific
notation before they go out; `1e+05` would otherwise be sent as a gene symbol
and come straight back as unresolved.

## Fetching everything

Calls default to `limit = 100`. `limit = NULL` fetches every match, behind a
guard rail:

```r
tsx_search_signatures(species_id = "...", limit = NULL)
#> Error:
#> ! 637,604 rows match (guard rail: 10,000).
#> i Narrow the filters, or pass limit = <n> to take the first n.
#> i To fetch them all: max_records = 637604 (about 6,377 requests).
```

Raise it deliberately with `max_records`.

## Vignettes

```r
vignette(package = "toxsignr")
```

* **Getting started** — installation, authentication, finding signatures
* **Connectivity mapping** — the flagship workflow, end to end
* **Interroger TOXsIgN depuis R** — the same ground, in French

## Reference

The full function-to-endpoint mapping, and the API quirks this package absorbs,
live in `docs/api-contract.md` in the main TOXsIgN repository.

There is also a Python client, [toxsign-py](https://github.com/SciLicium/toxsign-py),
with the same surface.
