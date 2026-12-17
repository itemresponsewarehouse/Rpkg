#' List IRW Collections
#'
#' Returns the collection registry: one row per collection, with its kind,
#' definition, the rule that produced it, and how complete its coverage is.
#'
#' Collections are labelled groupings of IRW tables — study designs (`rct`,
#' `clustered`, `q_matrix`), instrument families (`big_five`, `promis`), exact
#' instruments (`phq9`, `gad7`, `rses`, ...) and constructs (`depression`,
#' `math`). A table can belong to any number of them.
#'
#' @section Coverage:
#' `coverage` says how much of the warehouse the collection's rule actually
#' searched, and it matters when you need "all" of something:
#' \describe{
#'   \item{`metadata-complete`}{The rule read `irw_metadata()`, so it saw every
#'     documented table. Note this is not the same as the whole warehouse —
#'     `irw_metadata()` itself has gaps.}
#'   \item{`tagged-subset-only`}{The rule read the `construct name` tag, which
#'     is filled for only about half of documented tables, unevenly across the
#'     warehouses --- and NOT by age: in October 2026 the newest shard was 100%
#'     covered and the thinnest was shard 3 at 26%. The definition states the
#'     exact count searched. These collections should not be described as
#'     exhaustive, and `collections.html` on the site reports the current spread.}
#'   \item{`curated-only`}{Every member was chosen by hand. The exact-instrument
#'     collections are of this kind; see [irw_collection_members()] for how each
#'     of their members was identified.}
#' }
#'
#' @section Build-it-yourself tables:
#' Some tables IRW may not repost; it publishes a recipe that rebuilds them from
#' the source instead (see [irw_recipes()]). They can belong to collections, but
#' are counted apart: `n_tables` counts tables [irw_fetch()] can download, and
#' `n_recipe_tables` the extra ones you build with [irw_build()].
#'
#' @param kind Optional character vector. Filter to `"design"`, `"instrument"`
#'   and/or `"construct"`.
#' @return A tibble, one row per collection.
#' @seealso [irw_collection()], [irw_collection_members()], [irw_filter()]
#' @examplesIf irw_has_credentials() || nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' irw_collections()
#' irw_collections(kind = "instrument")
#' }
#' @export
irw_collections <- function(kind = NULL) {
  reg <- .fetch_collections_table()

  ##`n_tables` in the published registry is the count at build time. Membership
  ##and the registry are separate tables, so recompute rather than pass a number through
  ##that may now overstate what you can actually retrieve.
  members <- .fetch_collection_members_table()
  if (nrow(members) > 0L) {
    live <- table(members$collection)
    reg$n_tables <- as.integer(live[match(reg$collection, names(live))])
    reg$n_tables[is.na(reg$n_tables)] <- 0L
  }
  ##Build-it-yourself tables are counted apart: n_tables stays "what
  ##irw_fetch() can download".
  rmem <- .fetch_recipe_collection_members_table()
  rn <- table(rmem$collection)
  reg$n_recipe_tables <- as.integer(rn[match(reg$collection, names(rn))])
  reg$n_recipe_tables[is.na(reg$n_recipe_tables)] <- 0L

  if (!is.null(kind)) {
    valid <- unique(reg$kind)
    unknown <- setdiff(kind, valid)
    if (length(unknown) > 0L) {
      stop("Unknown kind(s): ", paste(sprintf("\"%s\"", unknown), collapse = ", "),
           ". Valid: ", paste(sprintf("\"%s\"", valid), collapse = ", "), ".",
           call. = FALSE)
    }
    reg <- reg[reg$kind %in% kind, , drop = FALSE]
  }

  reg[order(reg$kind, reg$collection), , drop = FALSE]
}


#' Get the Tables in an IRW Collection
#'
#' Returns the names of every IRW table in one collection, so they can be passed
#' straight to [irw_fetch()], [irw_save_bibtex()] or any other vectorised
#' accessor.
#'
#' Prints the collection's definition and, when the collection does not cover
#' the whole warehouse, says so — see the Coverage section of
#' [irw_collections()]. Suppress with `quiet = TRUE`.
#'
#' @param name Character. A single collection name, e.g. `"big_five"`.
#' @param quiet Logical. Suppress the definition/coverage message.
#' @param recipes Logical. Also return the collection's build-it-yourself
#'   tables, which [irw_fetch()] cannot download: build them with
#'   [irw_build()]. Default `FALSE`, so every name returned can be fetched.
#' @return A sorted character vector of table names.
#' @seealso [irw_collections()], [irw_filter()]
#' @examplesIf irw_has_credentials() || nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' tabs <- irw_collection("depression")
#' irw_save_bibtex(head(tabs, 3), output_file = file.path(tempdir(), "depression.bib"))
#'
#' # Compose with the numeric filters
#' irw_filter(collection = "depression", n_participants = c(500, Inf))
#'
#' # Cross-collection: math assessments administered in booklets
#' intersect(irw_collection("math"), irw_collection("multistage"))
#' }
#' @export
irw_collection <- function(name, quiet = FALSE, recipes = FALSE) {
  if (missing(name) || !is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be a single collection name. See `irw_collections()`.",
         call. = FALSE)
  }

  members <- .fetch_collection_members_table()
  reg <- .fetch_collections_table()

  if (!name %in% reg$collection) {
    ##A wrong slug is the common mistake, so spend a line suggesting the
    ##intended one rather than only saying no.
    near <- reg$collection[agrepl(name, reg$collection, max.distance = 0.34, ignore.case = TRUE)]
    hint <- if (length(near) > 0L) {
      paste0("\nDid you mean: ", paste(sprintf("\"%s\"", near), collapse = ", "), "?")
    } else {
      paste0("\nSee `irw_collections()` for the ", nrow(reg), " available.")
    }
    stop("No collection named \"", name, "\".", hint, call. = FALSE)
  }

  tables <- sort(unique(members$table[members$collection == name]))
  rmem <- .fetch_recipe_collection_members_table()
  rtables <- sort(unique(rmem$table[rmem$collection == name]))

  if (!quiet) {
    row <- reg[reg$collection == name, , drop = FALSE]
    message(sprintf("%s: %d table%s", name, length(tables),
                    if (length(tables) == 1L) "" else "s"))
    if (nrow(row) > 0L && !is.na(row$definition[1])) message("  ", row$definition[1])
    if (nrow(row) > 0L && !identical(row$coverage[1], "metadata-complete")) {
      message("  Coverage: ", row$coverage[1],
              " -- this collection does not search the whole warehouse; ",
              "see `irw_collections()`.")
    }
    if (length(rtables) > 0L) {
      message(sprintf(
        "  %s %d build-it-yourself table%s, not on Redivis (build with irw_build()): %s%s",
        if (recipes) "Includes" else "Plus", length(rtables),
        if (length(rtables) == 1L) "" else "s", paste(rtables, collapse = ", "),
        if (recipes) "" else sprintf(". Add them with irw_collection(\"%s\", recipes = TRUE).", name)))
    }
  }

  if (recipes) sort(unique(c(tables, rtables))) else tables
}


#' IRW Collection Membership
#'
#' The long membership table: one row per (table, collection) pair, with the
#' `basis` on which that membership was decided — a rule expression, or a
#' curator. Use this to ask the inverse question: what collections is a given
#' table in?
#'
#' @section Basis in the exact-instrument collections:
#' In the exact-instrument collections (`phq9`, `gad7`, `rses`, `cesd`,
#' `dass21`, `panas`, `tipi`, `pcl5`, `gse`, `erq`, `mspss`, `sd3`), `basis`
#' starts with how the table was identified as that instrument:
#' \describe{
#'   \item{`wording`}{The study's own item text matches the instrument.
#'     Identity is observed.}
#'   \item{`supplied`}{IRW identified the instrument and supplied its canonical
#'     wording, so a wording match only confirms that identification. Identity
#'     is asserted.}
#'   \item{`name`}{There is no usable English item text; only the table's
#'     metadata names the instrument.}
#' }
#' A note may follow after `"; "`: `"supplied; subscale: anxiety (7/21)"` for a
#' table holding one whole subscale, `"name; partial: 18/20 items"` for one
#' holding most of the scale. For the strictly verified set, keep rows whose
#' basis starts with `"wording"`, not rows equal to it.
#'
#' @param tables Optional character vector. Restrict to these table names.
#' @param collection Optional character vector. Restrict to these collections.
#' @param recipes Logical. Also return memberships of build-it-yourself tables
#'   (see [irw_recipes()]). Default `FALSE`.
#' @return A tibble with columns `table`, `collection`, `basis`, and
#'   `availability`: `"hosted"` (fetch with [irw_fetch()]) or `"recipe"` (build
#'   with [irw_build()]). A recipe table's `basis` is `"recipe"`, or in an
#'   exact-instrument collection the usual identification.
#' @seealso [irw_collections()], [irw_collection()]
#' @examplesIf irw_has_credentials() || nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' irw_collection_members(tables = "frac20")
#' irw_collection_members(collection = "q_matrix")
#'
#' # PHQ-9 tables whose own item text was checked against the instrument
#' m <- irw_collection_members(collection = "phq9")
#' m[startsWith(m$basis, "wording"), ]
#' }
#' @export
irw_collection_members <- function(tables = NULL, collection = NULL, recipes = FALSE) {
  members <- .fetch_collection_members_table()
  members$availability <- rep("hosted", nrow(members))
  if (recipes) {
    rmem <- .fetch_recipe_collection_members_table()
    rmem$availability <- rep("recipe", nrow(rmem))
    members <- rbind(members[, names(rmem)], rmem)
  }

  if (!is.null(tables)) {
    members <- members[tolower(members$table) %in% tolower(tables), , drop = FALSE]
  }
  if (!is.null(collection)) {
    members <- members[members$collection %in% collection, , drop = FALSE]
  }

  members[order(members$table, members$collection), , drop = FALSE]
}
