# irw (development version)

- Tables from the national exams collection (national and large-scale exam data prepared for the IRW by Santiago Rivadeneira Quintero, ben-domingue/irw#3498) now print a credit note on fetch that asks users to cite the original source as well, and `irw_save_bibtex()` appends a BibTeX entry for the collection, as for openESM.

- Tables from HealthMeasures (the PROMIS, Neuro-QOL and NIH Toolbox study deposits on Harvard Dataverse) now print a credit note on fetch that points to the original deposits and their guestbook, and `irw_save_bibtex()` appends a BibTeX entry for the HealthMeasures Dataverse, as for openESM.

- Collections can now include build-it-yourself tables (ben-domingue/irw#3956). By default nothing changes: `irw_collection()` and `irw_collection_members()` still return only tables `irw_fetch()` can download. When a collection also has recipe tables, `irw_collection()` says so; `recipes = TRUE` on either function adds them, and `irw_collection_members()` gains an `availability` column (`"hosted"` or `"recipe"`). `irw_collections()` gains `n_recipe_tables`; `n_tables` still counts downloadable tables only.

- New: build tables IRW may link to but not repost. Some sources are free to download but carry no licence, or ask that their files not be posted elsewhere (the General Social Survey, the European Social Survey, Johnson's IPIP-NEO-300 and others); for these the irw repository keeps a recipe that builds the IRW-format table from the user's own download, with a fingerprint of IRW's copy (ben-domingue/irw#3940). `irw_recipes()` lists them, `irw_recipe_info(name)` says where the data comes from and what you need, `irw_build(name)` runs the recipe on your machine and returns the table checked against IRW's copy, and `irw_verify(name, x)` checks a table built earlier. `irw_fetch()` on one of these tables now stops with an error naming `irw_build()` instead of reporting that the table does not exist. Recipes are downloaded from GitHub when called, not shipped, so they follow source updates between releases; pin one commit with `options(irw.recipes_ref = "<commit>")`. No data is shipped or cached anywhere but your own machine.

- New: `irw_conj_respondents()`, `irw_conj_tasks()` and `irw_conj_profiles()` return the three levels of a conjoint table as separate tables (ben-domingue/irw#3681). A conjoint table repeats a respondent's covariates (`cov_*`) and a task's details (`trial_*`) on every profile row, so summarising a covariate from it weights each respondent by their number of rows; `irw_conj_respondents()` has one row per respondent. `irw_conj_tasks()` adds, for each task, the number of profiles, whether it was answered, which profile was chosen and whether the respondent took the opt-out. The first two stop, naming the columns, if a value varies within its respondent or task. Joining the three gives back the stored table.

# irw 1.5.0

- **Breaking:** `irw_rank_compress()` gains `ties = c("error", "keep")` and by default now **stops** on a ranking with two items at one position. Rankings tables may hold ties (the 33 Debian vote tables, where equal ranks are part of the count, and `ojwang_2020_sweetpotato_traits`), and 1.4.0 renumbered tied items in input row order, so the same ballot came back as A before B or B before A depending only on the order of its rows, and neither is what the voter marked. `ties = "keep"` gives tied items one shared position, numbered densely (1, 1, 2). Tied rows now come out sorted by `item`. The help page also says plainly that the function is not a jurisdiction's counting rule: it does not stop at an overvote, treat a second write-in as a duplicate, or apply a skip limit.

- `irw_filter(source = "cov")` takes the covariance family's subject tags (ben-domingue/irw#3645): `construct_type` and `sample`, with core's values, so one value finds core and covariance tables alike, and a new covariance-only `framework` (the theory a matrix was assembled to test, such as `"TPB"` or `"TAM"`). A table matches when it has any value named; a value no table carries is an error listing those in use. Tables built since the last tagging pass have no tags yet and never match.

- `irw_cov_compute(method = "polychoric")` and `"tetrachoric"` recode each item to 1..k, its distinct observed values in order, before calling psych. psych counts categories from the value range, so items scored 0/5/10/15 or on 0-100 with few distinct values failed its eight-category limit. Results for items already coded 1..k are unchanged. A new `correct` argument (default 0.5, psych's own) sets the continuity correction; if psych fails with a correction, as it can on sparse tables, the call is retried once with `correct = 0` and a warning (#249).

- Eleventh and twelfth core shards: `item_response_warehouse_11` and `item_response_warehouse_12` join `.irw_datasource_specs$core`. Nothing moves: every table stays in the shard that holds it, and new core tables go to the newest shard. Both have published releases, so a copy of this package older than this entry already reaches them through shard discovery; listing them makes them visible without it.

- Tenth core shard: `item_response_warehouse_10` joins `.irw_datasource_specs$core`, because `item_response_warehouse_9` reached 990 of Redivis' 1000 tables. Nothing moves: every table stays in the shard that holds it, and new core tables go to shard 10. A copy of this package older than this entry reaches the new shard through shard discovery, since shard 10 has a published release (v1.0, 402 tables).

- Tables found via the Confidence Database (Rahnev et al., 2020) now print its credit note and citation on fetch, and `irw_save_bibtex()` appends its BibTeX entry, as for openESM (ben-domingue/irw#3686).

- `irw_fetch(name, source = "cov")` prints a one-line note, once per session, when samples in a published matrix table come from data another IRW table also holds (the record field `overlaps`; for example `gnambs_2018_rses10`'s Open Psychometrics samples and the core table `rosenberg_selfesteem`). Pooling both counts the same people twice. Silence it with `options(irw.overlap_note = FALSE)`, `IRW_OVERLAP_NOTE=0` or `suppressMessages()`.

- `irw_filter(source = "cov")` gains covariance filters: `n_vars` (most variables in one sample), `n_obs` (observations summed over samples), `n_samples` (`c(2, Inf)` keeps the meta-analytic SEM corpora), `matrix_type` (any matrix of a type named) and `is_pd` (`TRUE`: every matrix positive definite). Each answers per table; `license` works as before.

- `irw_cov2matrix()` and `irw_cov2list()` return per-variable reliabilities as `rel`, beside `sd` and `mean`, for covariance-family tables that report them (`stat = "rel"` rows; ben-domingue/irw#3607).

- `irw_filter()`, `irw_save_bibtex()` and `irw_info(table)` now work for `source = "cov"`, reading the covariance family's bibliography (irw_meta `cov_biblio`, first published 2026-11-18). They stopped with a message before. For `source = "cov"`, `irw_filter()` takes `license`; the other criteria are refused by name, and a matrix's size, N, kind of correlation and `is_pd` are in `irw_metadata(source = "cov")`. `irw_filter()` now lists a table once even when its metadata has a row per sample.

- `irw_fetch(name, source = "cov")` returns a published matrix in the source's variable order. Redivis does not keep row order (`burt_1915_emotions11` came back alphabetical), so the order is read from the record: `irw_metadata(source = "cov")`'s `variables` (names in published order separated by `" | "`, each optionally `" = description"`; ben-domingue/irw#3594). Each sample's cells come back as the lower triangle row by row, then its `sd` and `mean` rows, so `irw_cov2matrix()` lays the matrix out as printed. Values are untouched; a cell's two names may swap places, since (a, b) and (b, a) are the same cell. A table whose record has no `variables`, or whose names do not match, is returned as stored.

- Published covariance-family matrices may now hold cells the source did not report (rows with an empty `value`; ben-domingue/irw#3594). `irw_cov2matrix()` returns them as `NA` with a warning, and its new `complete = TRUE` returns the complete part instead: the matrix after dropping the fewest variables that leaves no blank cell (ties keep the variables listed first), with the dropped variables in the new `dropped` element. The IRW's `cov_metadata` judges `is_pd` on the same complete part. `irw_cov2list()` keeps such cells as `NA` without a warning, since metaSEM takes them.

- `irw_metadata(source = "cov")` now returns the covariance family's catalog (irw_meta `cov_metadata`, published 2026-11-17): one row per matrix (table and `group`) with its size, N, `stat`, whether SDs and means are given, the smallest eigenvalue and `is_pd`, and its record (`matrix_type`, `missing`, `population`, `source_citation`, `source_location`, `via`, `capture`, `verified`, `licence`, `licence_source`, `notes`). It stopped with a message before. `irw_filter()`, `irw_save_bibtex()` and `irw_info(table)` still stop for `source = "cov"` until the family's bibliography table is published.

- New: `irw_cov2list()` returns every sample of a multi-group covariance-family table in one call: a named list of matrices (named by `group` verbatim), a named vector of N, and the per-sample SDs and means. Meta-analytic SEM corpora in the family hold one study per group, and study variable sets differ, so each matrix is padded to the union of the variables (first-appearance order) with `NA` for a variable the study did not measure, diagonal included. `metaSEM::tssem1(x$matrices, x$n)` takes the result as it is. A table with no `group` column gives a one-element list. `irw_cov2matrix()` is unchanged and still asks for `group =` on a multi-group table.

- The covariance family is registered: `.irw_datasource_specs$cov` names `irw_cov:4e2q` (display name "IRW cov", first released 2026-11-17), and `source = "cov"` is accepted by `irw_fetch()`, `irw_list_tables()` and `irw_info()`. `irw_fetch(name, source = "cov")` returns a published matrix as published when `name` is in `irw_cov`, and otherwise computes the matrix of the core table `name`, as before. `irw_metadata()`, `irw_filter()`, `irw_save_bibtex()` and `irw_info(table_name)` stop with a message for `source = "cov"` until the family's metadata and bibliography tables are published; before this entry, an unknown source in those calls would have answered with core rows.

- New: item correlation and covariance matrices from any core table. `irw_fetch(name, source = "cov")` fetches the table's `id`, `item` and `resp` and returns its item-by-item matrix, computed by the new `irw_cov_compute()`. `cov_args` chooses the measure: `method` is `"pearson"` (default), `"spearman"`, `"kendall"`, `"polychoric"` or `"tetrachoric"` (the last two via psych, now in Suggests), or a function of your own that takes the person-by-item matrix and returns a symmetric item-by-item matrix. `type` is `"cor"` or `"cov"`, and `use` is `"pairwise"` (default, with each pair's n recorded) or `"complete"`. The result is in the layout of the new covariance family (ben-domingue/irw `data/covariance/README.md`): one row per cell of the lower triangle, with columns `stat`, `var1`, `var2`, `value` and `n`. Attributes record that it was computed, and how. `irw_cov2matrix()` turns it into a square matrix with N, pairwise n, SDs and means, ready for `lavaan(sample.cov =, sample.nobs =)`. Repeated-measures tables, tables over `max_items` (500), `max_rows` and non-core tables are refused with a reason. Published matrices, the family itself, are not reachable yet: the `irw_cov` dataset has no release.

- `irw_merge()` no longer drops members whose columns differ from the first table fetched. IRW tables carry different `cov_*` columns, so this happened on ordinary DOI families: `irw_merge("act_kay_2025")` announced 12 tables and returned 5 (20 of 88 items), and `irw_merge("chakraborty2026_IWAH_IRW")` returned NULL. Which members survived depended on which one was the anchor. Every fetched member is now stacked on the union of the columns, with NA where a member lacks a column (named in the summary), and a column whose class differs across members comes back as character. A member that cannot be fetched now raises a `warning()` as well as the message, so a partial merge cannot pass for a complete one (#224).

- `irw_merge()` groups by the data DOI as a last resort, for tables with no paper DOI that BibTex does not group either (ben-domingue/irw#3572). Paper DOI and BibTex still win when they group the table; this changes the result for a handful of tables.

- `irw_fetch()` no longer reports an export-quota error for a table whose name contains "quota" (e.g. `barnett_2025_quota_politicians`). The newer shard's not-found message names the table, and the quota check matched the word anywhere, so the fetch stopped before it tried the shard that holds the table. "quota" and "rate limit" now have to stand as words.

- `irw_fetch()` raises an error when Redivis returns nothing, or zero rows, for a table whose row count is above zero. While exports were being throttled this came back as NULL or an empty frame with no error, which looks like an empty table. A table that really has no rows still comes back empty.

- irw_filter(source = "conj") gains `levels_labelled` (`"full"`, `"partial"`, `"none"`). Conjoint tables whose deposits give no source for an attribute's displayed text now ship with the deposit's codes in a column named `attr_<name>_code`, rather than being left out: codes say which profiles share a level, which is all that position, task-order, fatigue and heterogeneity analyses need, but not what a level was. `levels_labelled = "full"` keeps the tables whose attributes are all text. Every table is returned by default. The column is in irw_metadata(source = "conj") from the first irw_meta release after 2026-11-11; an older release gives an error naming the column (ben-domingue/irw#3474).

- Ninth core shard: `item_response_warehouse_9` joins `.irw_datasource_specs$core`, because `item_response_warehouse_8` is nearing Redivis' 1000-table cap. Nothing moves: every table stays in the shard that holds it, and new core tables go to shard 9. A copy of this package older than this entry reaches the new shard through shard discovery once it has a published release.

- `irw_info()` called with no arguments now reports every data family (core, nominal, simsyn, competitions, conjoint and rankings), with table count and size for each and totals across them. It used to report core alone under a heading that read "Combined". `irw_info(source = "core")` gives the previous output.

- The help for `irw_fetch(max_rows =)` now says that the rows returned are the first `max_rows` in the table's stored order, not a random sample, and that this order can track the outcome (the first 20,000 rows of `narcissistic_personality_inventory` all have `resp = 1`). Do not generalise from a slice to the table.

# irw 1.4.0

- Second rankings shard: `irw_rank_2` joins `irw_rank` in `.irw_datasource_specs$rank`. FairVote's cast vote records took the family past Redivis' 1000-table cap, so `irw_rank` stops at about 950 tables and new rankings tables go to `irw_rank_2`. Nothing moves: every table stays in the shard that holds it, and `irw_fetch(source = "rank")`, `irw_list_tables(source = "rank")` and `irw_filter(source = "rank")` search both, newest first, as they already did for a single shard. A copy of this package older than this entry reaches the new shard through shard discovery once it has a published release (ben-domingue/irw#3024).

- **Breaking (column names):** `irw_long2resp()` names each item column by the item id itself — `q1`, `item10`, `1` — instead of prefixing it with `item_`. The item id is the key that joins a wide matrix back to the item text, to `irw_itemtext()` and to anything else keyed by item, so every such merge previously needed a strip step, and on a table whose items are already called `item10` the column came back as `item_item10` — two strips that are not the same one. The Python client already returned the ids, so the same table gave the two clients different column names, and a client-specific column name is a client-specific join (ben-domingue/irw#3221). The prefix is still applied internally, unconditionally, so that a numeric item id does not become a numeric column label mid-reshape and so that items named `a` and `item_a` cannot collide; it is mapped back rather than stripped, which is what keeps `myitem_x` from returning as `myx`. Two consequences for callers: a numeric item id now yields a column named by that number, which needs backticks in a formula (`` `1` ``) and must be renamed outright for `lavaan`, whose model-syntax parser rejects a name beginning with a digit even in backticks (the `sem-multilevel` article shows the rename; `mirt` and `ltm` take a matrix by position and need none), and `irw_check_resp()` reports the item names the caller passed or will see rather than prefixed ones. `irw_decode()` still understands an `item_` prefix, so a matrix built by an older version of this package decodes as before.

- **Breaking (column order):** `irw_long2resp()` returns the item columns in natural order — `item1`, `item2`, `item10` — instead of the order they happened to appear in the input rows. `stats::reshape()` orders columns by first appearance, and Redivis does not guarantee row order, so the same table fetched twice could hand back its columns differently, with no error; a caller feeding the matrix into IRT code by column position had no way to notice. The Python client sorted already but lexicographically, which puts `item10` before `item2`, so both clients now share one key definition (digit runs compare as numbers, everything else as text, case-insensitively) and return the same order for the same table (ben-domingue/irw#3221).

- **Breaking (default):** `irw_filter()`'s default `density` filter no longer caps at 1. `density` is **responses per person-item cell** -- `n_responses / (n_participants * n_items)` -- not the proportion of cells that are filled, so it is not bounded by 1: a table that measures a person-item pair more than once is legitimately above it. 768 of 6,720 core tables are above 1 (measured 2026-10-25), 700 of them carrying an occasion column (`wave`, `rater`, `trial_*`, `session`, ...), 122 carrying `date`, the largest 3,624.6 for a go/no-go task -- and the old default of `c(0.5, 1)` silently dropped every one of them, so no unfiltered `irw_filter()` call could return a repeated-measures table. The default is now `c(0.5, Inf)`: a lower bound only, which is what "exclude sparse matrices" was ever meant to do. Pass `density = c(0.5, 1)` for the old behaviour (ben-domingue/irw#3222).

- **Breaking:** irw_long2resp() no longer aggregates across an occasion column without being told to. The IRW standard defines nine ways a response can repeat and this reshape handled one: `wave` had a selector, while `rater`, `trial_*`, `session`, `order`, `period`, `block`, `subtest` and `timepoint` were dropped from the frame and then averaged together by the default `agg_method = "mean"` — so a table scored by several raters came back with cells that were the mean of raters who disagreed, a value no rater gave, and there was no argument a caller could pass to prevent it. New `occasion` argument chooses one, for any of those columns: `occasion = c(rater = "2")`, matched as a string exactly as `wave` is. When such a column keys a repeated `id`-`item` pair and you have named neither it nor an `agg_method`, the function now **stops** and names both ways forward rather than choosing an occasion for you; passing `agg_method` explicitly says that aggregating across it is what you want, and the message then names the column being pooled. The occasions kept are recorded on the result as the `"occasion"` attribute and any pooled as `"occasion_pooled"`, because a caller may have captured the messages and the MCP server discards them (ben-domingue/irw#3223).

- `redivis`'s advice to pin a qualified reference id is no longer printed. It is correct advice in general and wrong for this package: a reference id names one *version's* table, and a release cut rotates them — the 2026-09-04 `irw_meta` cut minted new ids for all thirteen tables at once — so there is nothing a caller can do with it. It was emitted once per dataset and once per table, so a single `irw_filter()` across the core shards produced dozens of them, which trains people to ignore warnings from this package including the ones that matter, like the shard-list and duplicate-name warnings beside it. Only that exact message is muffled, and only inside this package's own Redivis calls; every other `redivis` warning passes through. `irw_fetch()` already suppressed the table half of it and now suppresses the dataset half too (review P3, ben-domingue/irw#3229).

- irw_fetch() gains `max_rows` and `columns`, which the Python client has had and R has not. Both are pushed to Redivis, so only the rows and columns asked for are exported and counted against the account's quota: `irw_fetch("neurips_2020", max_rows = 100)` transfers a page rather than 19.8 million rows, and 326 IRW tables are over a million. A bounded fetch is never written to the disk cache, because a slice cannot stand in for the table; a cached whole table does serve a slice, with no export at all. A column the table does not have is an error naming the table, raised before the download rather than mistaken for a missing table by the shard search (ben-domingue/irw#3221).

- irw_filter() now rejects a non-numeric value for a numeric filter instead of reporting no matches. `irw_filter(n_responses = "abc")` compared a numeric column against a string, which R resolves lexicographically, so the answer was "0 tables matched" -- a type error wearing the clothes of a finding about the corpus. The Python client raises for the same call. Checked before any metadata is fetched, and the same check now covers the conjoint and competition filters, which had a message of their own (ben-domingue/irw#3221).

- irw_filter() gains four psychometric filters for `source = "core"`: `difficulty_spread` (the share of a table's observed response range that its item means cover — the p-value range on a dichotomous test, normalised so a 1–5 Likert table is comparable), `mean_item_rest_r`, `mean_abs_item_rest_r` and `prop_items_extreme` (the share of items at floor or ceiling). Until now the catalogue could only be filtered by shape — how many responses, items, participants — so "tables whose items hang together, spanning the scale, with no floor effects" was not an askable question. The columns are classical and model-free, with no IRT model fitted anywhere, so they are defined for every core table rather than the dichotomous sixth, and they take no position on what the items measure. Two cautions documented on the arguments: response direction is not harmonised across IRW, so a signed mean item-rest correlation near zero can mean a reverse-keyed scale rather than an incoherent one (compare it with the absolute version, whose gap from the signed one is the tell), and rest scores are a weaker statement about a sparse bank, where respondents see almost disjoint item sets, than about a 20-item questionnaire. The per-item rows behind the summaries are irw_meta's new `item_classical` table, one row per table-item. Requires the irw_meta release of 2026-10-21 or later (ben-domingue/irw#1710).

- The core, item text, conjoint and rankings shard lists are now a floor rather than the whole truth: once per session irw reads the Redivis organization catalog and includes any shard that continues a family it already knows about. A shard seeded after a release used to be invisible to every installed copy, and invisible *silently* — a shard absent from the spec list produces no loop iteration, so neither warning path could fire, and `irw_list_tables()`, `irw_metadata()` and `irw_filter()` just came back short. The seventh core warehouse released on 2026-10-15 with 761 tables and no released client could see any of them. Discovery extends a family but never invents one, so a genuinely new data family still errors as before; it adopts a shard only once that shard has a published version and is publicly readable; it appends and never reorders; and it needs no login. A discovered shard is pinnable by `irw_use_version()` like any other dataset. Switch it off with `options(irw.shard_discovery = FALSE)` or `IRW_SHARD_DISCOVERY=0` (ben-domingue/irw#3091).

- The published metadata is now the authority for which core tables exist. `irw_metadata()`, `irw_tags()`, the biblio frame and the collection-membership frame used to be intersected with a live listing of every warehouse shard before being returned, a step meant to hide a table during the few days between its withdrawal and the next metadata publish. An intersection can only shorten an answer, and when a shard was invisible to the installed client it silently dropped that shard's rows from the metadata too, so even the counts a user computed from the metadata were short. The intersection is gone and the opposite case is made explicit instead: a table withdrawn since the last metadata publish stays listed for those few days, and fetching it stops with a message saying that it is in the metadata but not in the warehouse and that the listing catches up on the next pipeline run. That message is raised from `irw_fetch()`, `irw_download()`, `irw_table_sets()` and item-text fetches alike. Removing the per-shard listing also removes most of the cost of a first metadata read: `irw_metadata()` went from 94 requests and 25 s to 4 requests and 2 s in a fresh session, with identical rows. `irw_list_tables()` is unchanged, since it enumerates the warehouses themselves and so also lists tables released after the last metadata publish (ben-domingue/irw#3127).

- Reading IRW from R needs no Redivis account again. The warehouse is public, and `redivis` 0.12.14 and later send read requests anonymously (redivis/redivis-r#47) now that Redivis has opened the dataset-level endpoints too (redivis/redivis-r#49). `irw_info()`, `irw_list_tables()`, `irw_filter()`, `irw_fetch()`, `irw_itemtext()` and the metadata functions all work with no login. The non-interactive stop added in 1.3.1 to keep `R CMD check` off a browser prompt has moved from opening a dataset to issuing a query, so it now guards only `irw_table_sets()`, which runs server-side SQL and which Redivis still requires a login for; it also still guards every warehouse call on a `redivis` older than 0.12.14, naming the upgrade. R only: the Python package and the MCP server always authenticate, so they still need an account (itemresponsewarehouse/Rpkg#202).

- New data family: rankings (`source = "rank"`), tables in which each respondent places a fixed set of options in order (ranked-choice ballots, jury rankings, survey ranking questions). The layout keeps `id`/`item`/`resp`, but `resp` is a *position* (1 = first choice) as recorded: skipped positions are gaps and a candidate marked twice keeps both rows. `irw_fetch()`, `irw_list_tables()`, `irw_info()`, `irw_metadata()` (the design record per table: method, seats, positions offered, ...), `irw_filter()` (`license`), `irw_license_options()` and `irw_save_bibtex()` take `source = "rank"`; `irw_fetch(dedup = TRUE)` leaves these tables alone. New `irw_rank_compress()` renumbers positions 1..k within each ranking and drops an item's later marks, which is what a person-by-item pivot or a Plackett-Luce fit needs first. The source is a shard list (`irw_rank`, ...) like core and conjoint, from day one. The standard is `data/rankings/README.md` in the irw repository (ben-domingue/irw#3024).

- irw_itemtext_licence(): the licence on a table's item wording, for the minority of tables whose wording its source released under an open licence (CC BY-SA, CC BY-NC, ...). irw_itemtext() prints that licence, its source and IRW's changes after fetching such a table, so the licence travels with the data rather than living only on the Redivis page. The record is `itemtext/itemtext_licences.csv` in the IRW repository, fetched once per session.

- irw_filter(source = "conj") gains `domain` (what a conjoint study is about: `"immigration_asylum"`, `"candidate_choice"`, ... ; a table can carry more than one) and `choice_object` (what one profile represents: `"person"`, `"policy"`, ...). Both columns are in irw_metadata(source = "conj") from the irw_meta release of 2026-10-13; the vocabulary and the tagging rules are in the irw repo's `data/conjoint/README.md` (ben-domingue/irw#2956).

- The conjoint source (`source = "conj"`) is now a shard list like core and item text, because `irw_conjoint` is near Redivis' 1000-table cap. Every shard is opened and searched newest-first; an unreleased shard is skipped with a warning. irw_list_tables(source = "conj") warns when a table name is published in more than one shard instead of merging the copies silently. One shard is configured until the second has a published release, so nothing changes for users yet (ben-domingue/irw#1975 did the same for item text).

- Documentation: the `source` argument is described as selecting the *data family* (core, nominal, competitions, simsyn, conjoint), and conjoint is no longer called experimental.

- irw_save_bibtex(source = "conj"): citations for conjoint tables, from irw_meta's new `conj_biblio` table.

- irw_metadata(source = "conj") returns irw_meta's `conj_metadata` (design counts and design facts per experiment), and irw_info() on a conjoint table now shows its description, DOI, licence and reference. irw_filter(source = "conj") filters on `n_respondents`, `n_attributes`, `outcome` ("choice"/"rating"), `country` and `license`, and irw_license_options(source = "conj") lists its licences.

- The error for a missing `redivis` client now prints an install command that works where it is pasted. `getOption("repos")` is the unresolved placeholder `"@CRAN@"` in a session with no profile, so under `Rscript` the command we told people to run failed with "trying to use CRAN without setting a mirror"; the message now resolves the mirror itself (reported by Padma Korsepati).

- The seventh and eighth core warehouses (`item_response_warehouse_7`, `item_response_warehouse_8`) are in the configured shard list. 1.3.1's list stopped at the sixth, so its table listings were short by 1,455 tables -- 961 in the seventh and 494 in the eighth, 20.4% of the core corpus, measured 2026-11-02 -- with nothing to say so: a shard absent from the list produces no loop iteration, so no warning path could fire. The eighth is where core tables released since 2026-10-21 land, so the gap was growing rather than fixed (itemresponsewarehouse/Rpkg#197, #215).

- `irw_info()` no longer reports the string `"NA"` as a table's source. A missing source note read back from the metadata as the two characters `NA` rather than as a missing value, and was printed as though it were a source (itemresponsewarehouse/Rpkg#200).
# irw 1.3.1

First CRAN release (accepted 2026-10-18).

Changes asked for in CRAN's review of the first submission:

- **Breaking:** irw_download() and irw_save_bibtex() no longer have a default output path; name the file with `path` / `output_file`. Nothing is written to the working directory by default.
- The table cache now defaults to `tools::R_user_dir("irw", "cache")` (e.g. `~/.cache/R/irw`) instead of `~/.cache/irw`, per CRAN policy. Tables cached by 1.3.0 are fetched again once. The Python package still defaults to `~/.cache/irw`; set `IRW_CACHE_DIR` for both to share one cache.
- Examples: the ones that need no network run as-is; the ones that query Redivis are in `\donttest{}` instead of `\dontrun{}`.
- `gnm` and `BradleyTerry2` added to Suggests (used by the irw_simdata_comp() example).
- Reading the warehouse needs a Redivis login (the README's 1.3.0-era "login optional" section was wrong and is reverted). Outside an interactive session, functions that read the warehouse now stop at once with instructions when no login is cached, instead of starting a browser login that waits forever. New irw_has_credentials() reports whether a login is available; the warehouse examples run only when it is TRUE.
- irw_simdata() and irw_simdata_comp(): `seed` no longer changes the caller's random number stream; it is restored on exit.

- irw_covariate_labels() and irw_covariates(labels = TRUE): the source's value labels for coded covariates, from irw_meta's new `covariate_labels` table; opt-in, irw_fetch() unchanged (ben-domingue/irw#1775)
- Docs: the exact-instrument collections (`phq9`, `gad7`, ...) and what their `basis` values mean, in `irw_collection_members()` and `irw_collections()` (ben-domingue/irw#1712)
- irw_fetch(): once-per-session credit note for tables found via openESM and similar collections (ben-domingue/irw#2421)
- irw_save_bibtex(): also returns the openESM citation for tables found via openESM (ben-domingue/irw#2421)

# irw 1.3.0

- On-disk table cache, shared with the Python package (#170)

# irw 1.2.2

- .retry_with_backoff(): retry transient failures on small reads (#167)

# irw 1.2.1

- irw_filter(): skip the density default for sources without a density column (#165)
- irw_table_sets(): per_item is NULL when the table has no resp column (#164)
- irw_imv(): call imv::imv.binary() instead of a private copy (#163)

# irw 1.2.0

- Show custom licence terms in irw_info() and flag "Custom" in irw_license_options() (#159)
- irw_table_sets(): accept several table names, like irw_fetch() (#158)
- warehouses.md: adding a warehouse is a three-repo change (irw#1733) (#157)

# irw 1.1.3

- Untrack irw.Rcheck/, and fix the ignore rule that was meant to stop it (#152)
- Add irw_text_2 as the second item-text shard (#151)
- Make item text a shard list, ahead of the 1000-table cap (#150)
- Address metadata tables by name; the pinned reference ids are dead (#148)
- irw_use_version(): read the whole corpus at one IRW version (#146)
- README: document irw_version() alongside the pinning functions (#145)
- irw_version(): one number for the whole corpus, and as-of-date lookup (#144)

# irw 1.1.2

- Drop release PRs from the generated NEWS.md entry (#142)
- Move redivis to Suggests and check for it at runtime (#141)

# irw 1.1.1

- Compare release timestamps in UTC so NEWS.md skips released PRs (#139)
- Strip the arrow namespace reference from swmd_mokken.rda (#138)
- Install libcurl headers so redivis builds on Ubuntu (#137)
- Don't fail release-prepare when Actions can't open the PR (#136)

# irw 1.1.0

## New features

- `irw_imv()` computes the InterModel Vigorish, and `irw_predict()` returns
  per-response predicted probabilities from a fitted `mirt` model. Together
  they support out-of-sample model comparison, walked through in the new
  "Comparing Models Out of Sample with the IMV" article (#131, #130).
- `irw_set_version()`, `irw_get_version()` and `irw_reset_version()` pin IRW
  data to a Redivis version, so an analysis can be reproduced against the data
  it was written for (#128).
- `irw_collections()`, `irw_collection()` and `irw_collection_members()` expose
  the curated groupings of IRW tables (#125).
- `irw_recode()`, `irw_recode_key()` and `irw_decode()` swap long identifiers
  for keyboard-friendly ones and back again (#123).
- `irw_table_sets()` summarizes the items and response values in a table with a
  server-side query, returning in seconds and without spending export quota.
  Exhausted quota is now reported as a quota error rather than a missing table
  (#121).

## Changed behavior

- `irw_simdata()` draws default discriminations for `model = "2PL"` and
  `"3PL"` from lognormal(0, 0.5) rather than lognormal(0.2, 0.2). The old
  spread put the middle half of items between 0.95 and 1.25, which is a Rasch
  model in all but name; the new one keeps the median at 1 and widens that
  range to 0.7-1.4. **Simulated data changes for a fixed seed** when `a` is not
  supplied — pass `a = rlnorm(n_item, 0.2, 0.2)` for the old behavior (#132).

## Documentation and infrastructure

- New article pairing IRW data with `mirt`, `ltm`, `psychotools` and other
  psychometrics packages (#124), and a pointer to the IRW project map (#127).
- Item text table names now resolve case-insensitively (#122).
- Tag splitting is unified on one parser (#126).
- Collections table references re-pinned to current Redivis IDs (#129).
- Releases are cut from the Actions tab: a workflow bumps the version, writes
  this file and opens a release PR, and merging it tags and publishes
  (#133, #134).
