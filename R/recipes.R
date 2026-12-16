# Recipes: tables IRW may link to but not redistribute.
#
# Some sources are free to download but carry no licence, or ask that their
# files not be posted elsewhere. For these the irw repository keeps a recipe
# (recipes/<source>.R) that builds the IRW-format table from the user's own
# download, and a fingerprint of IRW's copy (recipes/manifest.csv). The
# functions here list recipes, run one, and check a table against its
# fingerprint.
#
# Recipes and the shared helper (recipes/irw_recipe_helpers.R) are fetched
# from GitHub at call time, never shipped: a recipe changes when its source
# updates, and a copy tied to a CRAN release would leave users checking
# against a stale fingerprint. The package never keeps its own copy of the
# canonicalisation code either; irw_verify() runs the helper it downloads, so
# the package and the scripts cannot disagree about what "identical" means.
#
# No data is shipped or cached anywhere but the user's own machine.

.irw_recipe_columns <- c("table", "recipe", "source_title", "source_url", "access",
                         "why_not_hosted", "you_need", "n_responses",
                         "n_participants", "n_items", "sha256", "verified")

#' Where recipes are read from
#'
#' `options(irw.recipes_ref = "<commit>")` pins every recipe, the helper and
#' the manifest to one commit of ben-domingue/irw. `options(irw.recipes_base =
#' "<folder or URL>")` reads them from somewhere else entirely, such as a local
#' checkout of `recipes/` (used by the tests, and handy when writing a recipe).
#'
#' @keywords internal
#' @noRd
.irw_recipes_base <- function(ref = NULL) {
  base <- getOption("irw.recipes_base")
  if (!is.null(base)) return(sub("/?$", "/", base))
  ref <- ref %||% getOption("irw.recipes_ref", "main")
  paste0("https://raw.githubusercontent.com/ben-domingue/irw/", ref, "/recipes/")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

.irw_is_url <- function(x) grepl("^[a-z]+://", x)

#' Copy one file of recipes/ to a local path
#' @keywords internal
#' @noRd
.irw_recipe_get <- function(file, dest, ref = NULL) {
  src <- paste0(.irw_recipes_base(ref), utils::URLencode(file))
  if (!.irw_is_url(src)) {
    src <- paste0(.irw_recipes_base(ref), file)
    if (!file.exists(src)) stop("Recipe file not found: ", src, call. = FALSE)
    file.copy(src, dest, overwrite = TRUE)
    return(invisible(src))
  }
  response <- tryCatch(
    httr::GET(src, httr::timeout(60), httr::write_disk(dest, overwrite = TRUE)),
    error = function(e) NULL
  )
  if (is.null(response) || httr::status_code(response) != 200) {
    unlink(dest)
    stop("Could not download\n  ", src, "\n",
         "Check your internet connection and try again.", call. = FALSE)
  }
  invisible(src)
}

#' List the tables that can be built from a recipe
#'
#' Some data sets are free to download but IRW may not repost them: the
#' source has no licence, or its terms ask that the files be linked rather than
#' posted elsewhere. For each of these IRW publishes a recipe, an R script that
#' builds the same IRW-format table from the file you get from the source, and
#' a fingerprint of IRW's own copy so you can check that yours is identical.
#' These tables are not on Redivis, so [irw_fetch()] cannot return them; build
#' one with [irw_build()].
#'
#' The list is read from `recipes/manifest.csv` in the
#' [irw repository](https://github.com/ben-domingue/irw/tree/main/recipes)
#' once per session.
#'
#' @param refresh Logical. Download the list again even if this session
#'   already has it.
#' @return A tibble with one row per table: `table`, `recipe` (the script that
#'   builds it), `source_title`, `source_url`, `access` (`"open"`: the recipe
#'   downloads the file itself; `"registration"`: you download it after a free
#'   login and pass it to [irw_build()] as `raw`), `why_not_hosted`,
#'   `you_need`, the counts `n_responses`, `n_participants` and `n_items`,
#'   `sha256` (of the canonical CSV), `verified` (date the fingerprint was last
#'   checked), `raw_dir` (where the recipe looks for the raw file), and
#'   `resp_sum` and `resp_na` (sum and number of missing values of `resp`).
#' @seealso [irw_recipe_info()], [irw_build()], [irw_verify()]
#' @examplesIf nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' irw_recipes()
#' }
#' @export
irw_recipes <- function(refresh = FALSE) {
  key <- .irw_recipes_base()
  cached <- .irw_env$recipes
  if (!refresh && !is.null(cached) && identical(attr(cached, "irw_base"), key)) {
    return(cached)
  }
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  .irw_recipe_get("manifest.csv", f)
  m <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                       encoding = "UTF-8")
  missing <- setdiff(.irw_recipe_columns, names(m))
  if (length(missing)) {
    stop("The recipe list does not have the expected columns (missing: ",
         paste(missing, collapse = ", "), "). This package may be out of date; ",
         "please report it at\n  https://github.com/itemresponsewarehouse/Rpkg/issues",
         call. = FALSE)
  }
  for (k in intersect(c("n_responses", "n_participants", "n_items", "resp_sum", "resp_na"), names(m)))
    m[[k]] <- as.numeric(m[[k]])
  # Added after the first manifest; an older one reads with them missing.
  for (k in c("resp_sum", "resp_na")) if (!k %in% names(m)) m[[k]] <- NA_real_
  if (!"raw_dir" %in% names(m)) m$raw_dir <- NA_character_
  m <- tibble::as_tibble(m)
  attr(m, "irw_base") <- key
  .irw_env$recipes <- m
  m
}

#' The manifest row for one table, or NULL
#' @keywords internal
#' @noRd
.irw_recipe_row <- function(name) {
  m <- irw_recipes()
  hit <- m[m$table == name, , drop = FALSE]
  if (!nrow(hit)) {
    # Table names are case-sensitive in IRW, but a near miss deserves a hint.
    near <- m$table[tolower(m$table) == tolower(name)]
    stop(sQuote(name, q = FALSE), " is not a recipe table.",
         if (length(near)) paste0(" Did you mean ", sQuote(near[1], q = FALSE), "?"),
         "\nSee irw_recipes() for the list.", call. = FALSE)
  }
  as.list(hit[1, ])
}

#' Whether a name is a recipe table; FALSE whenever the list cannot be read
#' @keywords internal
#' @noRd
.irw_is_recipe_table <- function(name) {
  m <- tryCatch(irw_recipes(), error = function(e) NULL)
  !is.null(m) && name %in% m$table
}

#' The message irw_fetch() gives for a recipe table
#' @keywords internal
#' @noRd
.irw_recipe_fetch_message <- function(name) {
  row <- .irw_recipe_row(name)
  paste0(
    sQuote(name, q = FALSE), " is not on Redivis: IRW may link to its source but not ",
    "repost it (", row$why_not_hosted, "). Build it yourself with\n",
    "  irw_build(\"", name, "\")\n",
    "What you need: ", row$you_need, "\n",
    "See irw_recipe_info(\"", name, "\")."
  )
}

#' Describe the recipe for one table
#'
#' Prints where the table's data comes from, why IRW does not host it, what
#' you need to build it, and the counts of IRW's copy.
#'
#' @param name Character. A table listed by [irw_recipes()].
#' @return The table's row of [irw_recipes()], as a list, invisibly.
#' @seealso [irw_build()]
#' @examplesIf nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' irw_recipe_info("gss_wordsum")
#' }
#' @export
irw_recipe_info <- function(name) {
  row <- .irw_recipe_row(name)
  fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  cat(
    "Table:        ", row$table, "\n",
    "Source:       ", row$source_title, "\n",
    "              ", row$source_url, "\n",
    "Access:       ", row$access, "\n",
    "Not hosted:   ", row$why_not_hosted, "\n",
    "You need:     ", row$you_need, "\n",
    "IRW's copy:   ", fmt(row$n_responses), " responses, ", fmt(row$n_participants),
    " participants, ", fmt(row$n_items), " items\n",
    "Fingerprint:  sha256 ", row$sha256, " (checked ", row$verified, ")\n",
    "Recipe:       ", .irw_recipes_base(), row$recipe, "\n",
    "Build it:     irw_build(\"", row$table, "\")\n",
    sep = ""
  )
  invisible(row)
}

#' The recipe helper, sourced into a private environment once per session
#' @keywords internal
#' @noRd
.irw_recipe_helper <- function() {
  key <- .irw_recipes_base()
  h <- .irw_env$recipe_helper
  if (!is.null(h) && identical(attr(h, "irw_base"), key)) return(h)
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f))
  .irw_recipe_get("irw_recipe_helpers.R", f)
  h <- new.env(parent = baseenv())
  sys.source(f, envir = h, keep.source = FALSE)
  attr(h, "irw_base") <- key
  .irw_env$recipe_helper <- h
  h
}

.irw_recipe_check_hash_support <- function() {
  if (getRversion() < "4.5.0" && !requireNamespace("digest", quietly = TRUE)) {
    stop("Checking a recipe needs R >= 4.5, or the digest package: ",
         "install.packages(\"digest\").", call. = FALSE)
  }
}

#' Build a table from its recipe
#'
#' Runs the recipe for a table IRW cannot host (see [irw_recipes()]) on your
#' own machine, checks the result against the fingerprint of IRW's copy, and
#' returns it.
#'
#' The recipe script and the shared helper are downloaded from the
#' [irw repository](https://github.com/ben-domingue/irw/tree/main/recipes)
#' into a folder under `dir`, and run there in a fresh environment. Before it
#' runs, the script's URL and SHA-256 are printed; to run a reviewed version,
#' pin a commit with `options(irw.recipes_ref = "<commit>")`. For an open
#' source the recipe downloads the raw file itself; for one that needs a
#' (free) login, download the file yourself and pass its path as `raw`. The
#' raw file is kept in the folder, so building the same source again does not
#' download it again.
#'
#' A recipe builds every table that comes from its source, so building one
#' GSS table builds all three; the others are written as CSV files to the same
#' folder. Recipes that read SPSS, Stata or SAS files need the haven package.
#'
#' Two checks are made. If the raw file differs from the one IRW processed
#' (the source may have been updated), the recipe warns and carries on. If the
#' built table differs from IRW's copy, it warns again. Either way the result
#' is returned, marked unverified.
#'
#' Nothing is uploaded and nothing is cached outside `dir`.
#'
#' @param name Character. A table listed by [irw_recipes()].
#' @param raw Character vector of paths to raw files you downloaded from the
#'   source, for recipes whose `access` is not `"open"`. They are copied into
#'   the folder where the recipe looks for them.
#' @param dir Folder to build in. A subfolder `recipes/<source>` is used.
#'   Defaults to [irw_cache_dir()].
#' @return A data frame in canonical order (columns `id`, `item`, `resp`,
#'   then any of `resp_raw`, `wave`, `treat`, `rt`, `date`, then the rest
#'   alphabetically; rows sorted by `id`, `item`). Attribute `irw_recipe` is a
#'   list: `table`, `verified` (`TRUE` only when both checks passed),
#'   `matched` (the table equals IRW's copy), `raw_matched` (the raw file
#'   equals the one IRW processed), `counts`, and `path` of the CSV written.
#' @seealso [irw_recipes()], [irw_recipe_info()], [irw_verify()]
#' @examplesIf nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' # A small source: downloads 0.7 MB from OSF; needs haven.
#' kids <- irw_build("PPCDRSSA_FranciscoJ_2023_KIDS", dir = tempdir())
#' attr(kids, "irw_recipe")$verified
#'
#' # A login-gated source: download the file from the ESS Data Portal first.
#' # irw_build("ess11_pvq21", raw = "ESS11e04_3.zip")
#' }
#' @export
irw_build <- function(name, raw = NULL, dir = irw_cache_dir()) {
  if (missing(name) || !is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be one table name; see irw_recipes().", call. = FALSE)
  }
  row <- .irw_recipe_row(name)
  .irw_recipe_check_hash_support()

  src <- sub("\\.R$", "", row$recipe)
  work <- file.path(path.expand(dir), "recipes", src)
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  raw_dir <- if (is.na(row$raw_dir) || !nzchar(row$raw_dir)) "raw" else row$raw_dir
  raw_dest <- file.path(work, raw_dir)

  if (!is.null(raw)) {
    raw <- path.expand(raw)
    gone <- raw[!file.exists(raw)]
    if (length(gone)) stop("File not found: ", paste(gone, collapse = ", "), call. = FALSE)
    dir.create(raw_dest, recursive = TRUE, showWarnings = FALSE)
    for (f in raw) {
      to <- file.path(raw_dest, basename(f))
      if (!identical(normalizePath(f), normalizePath(to, mustWork = FALSE))) {
        message("Copying ", basename(f), " to ", raw_dest)
        file.copy(f, to, overwrite = TRUE)
      }
    }
  } else if (!identical(row$access, "open") &&
             !length(list.files(raw_dest, recursive = TRUE))) {
    # Never automate a login: say what to download and stop.
    stop(sQuote(name, q = FALSE), " needs a file you download yourself.\n", row$you_need,
         "\nThen run irw_build(\"", name, "\", raw = \"<path to the file>\").",
         call. = FALSE)
  }

  helper_path <- file.path(work, "irw_recipe_helpers.R")
  script_path <- file.path(work, row$recipe)
  .irw_recipe_get("irw_recipe_helpers.R", helper_path)
  url <- .irw_recipe_get(row$recipe, script_path)
  message("Running ", url, "\n  sha256 ", .irw_file_sha256(script_path),
          "\n  in ", work)

  .irw_recipe_check_packages(script_path)

  log <- new.env(parent = emptyenv())
  old <- options(irw.recipe_log = log)
  on.exit(options(old), add = TRUE)
  raw_matched <- TRUE
  withCallingHandlers(
    sys.source(script_path, envir = new.env(parent = globalenv()),
               chdir = TRUE, keep.source = FALSE),
    warning = function(w) {
      if (grepl("^Raw file differs", conditionMessage(w))) raw_matched <<- FALSE
    }
  )

  res <- log[[name]]
  if (is.null(res)) {
    # A source with one file per table (KDD Cup) skips tables whose file is
    # missing, so the likeliest cause is that file.
    stop("The recipe ran but did not build ", sQuote(name, q = FALSE), ".\n",
         "If its source has a separate file for each table, the file for this ",
         "one is probably missing from\n  ", raw_dest, "\n",
         "(see irw_recipe_info(\"", name, "\")). Otherwise the recipe and this ",
         "package may be out of step; please report it at\n  ",
         "https://github.com/itemresponsewarehouse/Rpkg/issues", call. = FALSE)
  }
  others <- setdiff(ls(log), name)
  if (length(others)) {
    message("Also built: ", paste(sort(others), collapse = ", "), " (CSV files in ", work, ")")
  }
  verified <- isTRUE(res$matched) && raw_matched
  if (!verified) {
    message(name, " is unverified: ",
            if (!raw_matched) "the raw file differs from the copy IRW processed",
            if (!raw_matched && !isTRUE(res$matched)) ", and ",
            if (!isTRUE(res$matched)) "the table differs from IRW's copy", ".")
  }
  out <- res$data
  attr(out, "irw_recipe") <- list(table = name, verified = verified,
                                  matched = isTRUE(res$matched),
                                  raw_matched = raw_matched,
                                  counts = res$got,
                                  path = normalizePath(file.path(work, res$path), mustWork = FALSE))
  out
}

.irw_file_sha256 <- function(path) {
  if (getRversion() >= "4.5.0") return(unname(tools::sha256sum(path)))
  digest::digest(file = path, algo = "sha256")
}

#' Stop early, and clearly, when a recipe calls a package that is not installed
#' @keywords internal
#' @noRd
.irw_recipe_check_packages <- function(script_path) {
  code <- readLines(script_path, warn = FALSE)
  code <- sub("#.*$", "", code)
  pkgs <- unique(unlist(regmatches(code, gregexpr("[A-Za-z][A-Za-z0-9.]*(?=:::?)", code, perl = TRUE))))
  pkgs <- setdiff(pkgs, c("base", "utils", "tools", "stats", "methods"))
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("This recipe needs ", paste(missing, collapse = ", "), ": install.packages(",
         paste0("\"", missing, "\"", collapse = ", "), ")", call. = FALSE)
  }
  invisible(TRUE)
}

#' Check a table against IRW's copy
#'
#' Compares a table you built (with [irw_build()] or by running a recipe
#' script) with the fingerprint of IRW's copy: the numbers of rows,
#' participants and items, the sum and number of missing values of `resp`, and
#' a SHA-256 hash of the table in canonical form.
#'
#' Pass the CSV file a recipe wrote, or a data frame. A file is hashed as it
#' is, so it must be the file the recipe wrote, unedited. A data frame is put
#' in canonical form and hashed; it must have the column types the recipe
#' produced, so a table read back from CSV with different types (for example
#' an `id` read as numbers) can match on every count and still fail the hash.
#' Pass the file in that case.
#'
#' The canonical form and hash are computed by the helper the recipes
#' themselves use, downloaded from the irw repository.
#'
#' @param name Character. A table listed by [irw_recipes()].
#' @param x A data frame, or the path of a CSV file.
#' @return A data frame with one row per check (`check`, `expected`, `got`,
#'   `ok`), invisibly, with attribute `matched` (`TRUE` when every check
#'   passed). The checks are also printed. `resp_sum` and `resp_na` are
#'   checked when the recipe list carries them.
#' @seealso [irw_build()]
#' @examplesIf nzchar(Sys.getenv("IRW_RUN_EXAMPLES"))
#' \donttest{
#' kids <- irw_build("PPCDRSSA_FranciscoJ_2023_KIDS", dir = tempdir())
#' irw_verify("PPCDRSSA_FranciscoJ_2023_KIDS", kids)
#' irw_verify("PPCDRSSA_FranciscoJ_2023_KIDS", attr(kids, "irw_recipe")$path)
#' }
#' @export
irw_verify <- function(name, x) {
  row <- .irw_recipe_row(name)
  .irw_recipe_check_hash_support()
  h <- .irw_recipe_helper()
  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    sha <- h$recipe_sha256(x)
    df <- utils::read.csv(x, colClasses = c(id = "character", item = "character"),
                          stringsAsFactors = FALSE, encoding = "UTF-8")
    got <- h$recipe_summary(df)
  } else if (is.data.frame(x)) {
    df <- h$recipe_canonical(x)
    got <- h$recipe_summary(df)
    sha <- h$recipe_hash(df)
  } else {
    stop("`x` must be a data frame or the path of a CSV file.", call. = FALSE)
  }
  keys <- c("rows", "ids", "items", "resp_sum", "resp_na")
  expected <- c(row$n_responses, row$n_participants, row$n_items, row$resp_sum, row$resp_na)
  have <- !is.na(expected)
  num <- function(v) format(v, scientific = FALSE, trim = TRUE)
  checks <- data.frame(
    check = c(keys[have], "sha256"),
    expected = c(num(expected[have]), row$sha256),
    got = c(num(unlist(got[keys])[have]), sha),
    stringsAsFactors = FALSE
  )
  checks$ok <- c(mapply(function(a, b) isTRUE(all.equal(a, b)),
                        expected[have], unlist(got[keys])[have], USE.NAMES = FALSE),
                 identical(sha, row$sha256))
  for (i in seq_len(nrow(checks))) {
    message(sprintf("  %-8s %s  %s", checks$check[i],
                    if (checks$ok[i]) "ok      " else "MISMATCH", checks$got[i]))
  }
  matched <- all(checks$ok)
  if (matched) {
    message(name, ": identical to IRW's copy.")
  } else if (all(utils::head(checks$ok, -1)) && !is.character(x)) {
    message(name, ": counts match but the hash does not. If this table was read ",
            "back from a CSV, column types may differ from the recipe's; pass ",
            "the file's path instead.")
  } else {
    message(name, ": differs from IRW's copy.")
  }
  attr(checks, "matched") <- matched
  invisible(checks)
}
