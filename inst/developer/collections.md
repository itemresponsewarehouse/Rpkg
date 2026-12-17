# Collections: what they are, and why adding one is a data change

Maintainer note (not user-facing). Companion to `tags.md` and `warehouses.md`.
Issue [#1633](https://github.com/ben-domingue/irw/issues/1633).

## Current state

| source | collections? | registry | CSVs | Redivis tables |
|---|---|---|---|---|
| `core` | yes | `src/collections/registry.csv` | `src/metadata/collections.csv`, `collection_members.csv` | `irw_meta` / `collections`, `collection_members` |
| `nom` / `comp` / `sim` | no | — | — | — |

The list of sources with collections lives in **one place**:
`.irw_collection_sources` in `R/redivis-config.R`. `filter.R` and `explore.R`
read it rather than testing `source == "core"` — same pattern as
`.irw_tag_sources`.

## The shape, and why

A collection is a labelled group of tables. Tables belong to **many**
collections at once (610 of them do), so membership is stored long — one row per
`(table, collection)` — not as a column per collection.

That is the load-bearing decision. `irw_filter()` hardcodes its argument list
three times, the Python package has three separate constants, and the site needs
four coordinated edits. With a column-per-collection design every new collection
would be an ~8-file change across three repos. With long format plus one generic
`collection=` argument, **adding a collection is a data change**: one line in
`src/collections/registry.csv`, no code anywhere.

So: do not add per-collection branches, arguments, or constants. If you find
yourself writing `if (collection == "big_five")`, stop.

## Two tables, handled differently

- `collections` — the registry, one row per collection. **No `table` column**,
  so `.fetch_collections_table()` must NOT call
  `.irw_filter_rows_to_live_tables()`; that would error or silently empty it.
- `collection_members` — long, hosted tables only. **Not** live-filtered:
  since ben-domingue/irw#3127 both packages return it as published, so every
  row in it reaches every installed client.
- `recipe_collection_members` — same columns, build-it-yourself tables only
  (ben-domingue/irw#3956). It is a separate table precisely because of the
  line above: a recipe row in `collection_members` would come back from
  `irw_collection()` in old clients, and `irw_fetch()` would fail on it.
  `.fetch_recipe_collection_members_table()` reads an irw_meta version without
  it as empty. Recipe tables appear only with `recipes = TRUE`, and
  `irw_collections()` counts them in `n_recipe_tables`, never in `n_tables`.

`irw_collections()` recomputes `n_tables` from the members rather than passing
the published column through: membership and the registry are two tables and
can disagree for their own reasons.

## Coverage is not decoration

`coverage` records how much of the warehouse a collection's rule actually
searched:

- `metadata-complete` — read `irw_metadata()`, so it saw every documented table.
  Still not the whole warehouse: `irw_metadata()` itself has gaps (no w5/w6
  rows, ~403 tables missing).
- `tagged-subset-only` — read the `construct name` tag, not just "has a tags
  row". Most rows added by auto-tagging (#1704) have no construct name, so this
  is about half of documented tables: 2,467 of 4,495 on 2026-09-23 (w1 98%,
  w2 77%, **w3 26%, w4 27%, w5 30%**, w6 52%). Biased toward older tables. Not
  "all" of anything. The exact count is appended to each definition.
- `curated-only` — chosen by hand (`continuous_response` and the
  exact-instrument collections).

`irw_collection()` prints this when it is not `metadata-complete`. That message
is the feature, not noise — someone assembling a meta-analytic corpus from
`irw_collection("depression")` needs to know it searched only about half the corpus.
Do not quiet it by default.

## Three invariants that break silently

**1. `collection` must not go in `tag_filters`.** It has its own table keyed on
`table`, so `irw_filter()` handles it in a separate block modelled on `license`.
Routing it through `tag_filters` sends it into the loop testing
`colname %in% colnames(tags)`, which finds no such column, warns "Ignored", and
**returns unfiltered results**. `test-collections.R` has a regression test
asserting an unknown collection errors rather than warns. Keep it.

**2. Join table names case-insensitively.** `metadata.csv` preserves original
case (307 rows are not lower-case); the tags CSV is lower-cased. A
case-sensitive join silently drops those 307 tables. Every comparison in the
package uses `tolower()` on both sides.

**3. Never write `##'` at the start of a comment line.** roxygen reads the `#'`
inside it as a documentation directive, and the result is garbage entries in
NAMESPACE. Likewise, do not insert code between an existing roxygen block and
the function it documents — that silently reassigns the documentation to your
new function.

## Exact-instrument collections, and what `basis` holds there

Twelve `curated` collections of kind `instrument` (`phq9`, `gad7`, `rses`, `cesd`,
`dass21`, `panas`, `tipi`, `pcl5`, `gse`, `erq`, `mspss`, `sd3`; ben-domingue/irw#1712,
live 2026-09-30) list the tables that administered one specific instrument. They sit
beside the looser `cname:` collections (`depression`, `self_esteem`, `affect_panas`)
and replace none of them.

Their `basis` is not a rule expression. It **starts** with `wording`, `supplied` or
`name` (how the table's identity as that instrument was decided), and may carry a
note after `"; "` (`"supplied; subscale: anxiety (7/21)"`). The note rides inside
`basis` because the pipeline publishes only `table` and `basis` from a curated file.
So:

- anything filtering on it must use `startsWith(basis, "wording")`, never `==`;
- do not split `basis` into more columns here. Adding a published `note` column is
  a pipeline change (`10_collections.R`), and then a change to both packages
  together, not a package-only one.

How the members were chosen, and how to add an instrument, is in
`src/collections/README` (section "exact-instrument collections"). Nothing in this
package is specific to them: they are ordinary `curated-only` collections.

## Adding a collection

1. Add a line to `src/collections/registry.csv` (rule grammar in
   `src/collections/README`).
2. `cd src/metadata && Rscript 10_collections.R` — needs no credentials.
3. Check `collections_report.txt`; for a `cname:` rule, spot-check the matched
   construct names, since a broad regex is the easy mistake.
4. Upload with the site-update skill's `upload_meta.py`.

Nothing in this package changes.
