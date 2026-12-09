## Submission

This is an update to irw 1.4.0, accepted on 2026-11-02. It is our scheduled December release, sent now rather than mid-month so that it is not waiting on you over the holiday closure. irw has no reverse dependencies.

It is a little sooner than the one to two months the policy suggests because it carries three corrections where 1.4.0 returns a wrong result without saying so. We held them for this release rather than sending a 1.4.1 four weeks after 1.4.0.

* irw_merge() dropped every member table whose columns differed from the first one fetched. On ordinary multi-table families it announced 12 tables and returned 5. It now stacks all members on the union of their columns and warns if a member cannot be fetched.

* irw_fetch() returned NULL or an empty data frame, with no error, when the host returned nothing for a table that has rows. It now raises an error. It also no longer stops with a false export-quota error on a table whose name contains the word "quota".

* irw_rank_compress() put two items ranked equal in whichever order their rows happened to arrive in, so the same ballot could come back either way. It now stops on a tie by default, and ties = "keep" gives tied items one shared position. This is the one breaking change in the release; NEWS.md gives the reasoning and the migration.

The main new feature is a covariance-matrix data family: irw_fetch(source = "cov") returns published correlation and covariance matrices, or computes one from any item response table, with irw_cov_compute(), irw_cov2matrix() and irw_cov2list() to turn it into input for lavaan or metaSEM. psych is added to Suggests for polychoric and tetrachoric correlations, and every use is guarded by requireNamespace(). Four newly published core warehouse datasets are added to the list the package reads; 1.4.0 already finds them through shard discovery, so this is not a correction. See NEWS.md for the rest.

As in 1.4.0, nothing in this submission downloads data on your machines. The warehouse examples are inside \donttest{} and gated on irw_has_credentials() || nzchar(Sys.getenv("IRW_RUN_EXAMPLES")), which CRAN sets neither of. We run them in continuous integration, in a job with no login.

## R CMD check results

0 errors | 0 warnings | 1 note

* The note is the one 1.4.0 carried: a Suggested package not in a mainstream repository, below.

## Suggested package not in mainstream repositories

redivis (the client for the Redivis platform that hosts the Item Response Warehouse) is in Suggests and is available from r-universe, declared in Additional_repositories: https://redivis.r-universe.dev. Every use is guarded by requireNamespace(), so the package checks cleanly without it, and is checked that way in continuous integration on every commit.
