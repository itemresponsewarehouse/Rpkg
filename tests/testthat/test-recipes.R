library(testthat)

# Every test reads recipes from tests/testthat/fixtures/recipes, a synthetic
# source with invented data, never from GitHub. fixtures/recipes/
# irw_recipe_helpers.R is a copy of ben-domingue/irw's recipes/ helper, kept
# here only so the tests run offline; the package itself always downloads it.
local_recipes <- function(env = parent.frame()) {
  skip_if(getRversion() < "4.5.0" && !requireNamespace("digest", quietly = TRUE),
          "hashing needs R >= 4.5 or digest")
  withr::local_options(irw.recipes_base = test_path("fixtures", "recipes"), .local_envir = env)
  e <- irw:::.irw_env
  old <- mget(c("recipes", "recipe_helper"), envir = e, ifnotfound = list(NULL, NULL))
  withr::defer({
    for (k in names(old)) {
      if (is.null(old[[k]])) suppressWarnings(rm(list = k, envir = e)) else assign(k, old[[k]], envir = e)
    }
  }, envir = env)
  e$recipes <- NULL
  e$recipe_helper <- NULL
}

toy_raw <- function() test_path("fixtures", "recipes-raw", "toy.csv")

test_that("irw_recipes() reads the manifest with numeric counts", {
  local_recipes()
  m <- irw_recipes()
  expect_s3_class(m, "tbl_df")
  expect_identical(m$table, c("toy_ab", "toy_c"))
  expect_type(m$n_responses, "double")
  expect_identical(m$raw_dir, c("raw/toy", "raw/toy"))
})

test_that("a manifest without the expected columns is refused", {
  local_recipes()
  dir <- withr::local_tempdir()
  writeLines('"table","recipe"\n"x","x.R"', file.path(dir, "manifest.csv"))
  withr::local_options(irw.recipes_base = dir)
  expect_error(irw_recipes(refresh = TRUE), "expected columns")
})

test_that("an unknown name is an error that points at irw_recipes()", {
  local_recipes()
  expect_error(irw_recipe_info("nope"), "not a recipe table")
  expect_error(irw_recipe_info("TOY_AB"), "Did you mean 'toy_ab'")
})

test_that("irw_recipe_info() prints the row and how to build it", {
  local_recipes()
  out <- capture.output(row <- irw_recipe_info("toy_ab"))
  expect_true(any(grepl('irw_build("toy_ab")', out, fixed = TRUE)))
  expect_identical(row$table, "toy_ab")
})

test_that("a login-gated source with no raw file stops with what you need", {
  local_recipes()
  dir <- withr::local_tempdir()
  expect_error(irw_build("toy_ab", dir = dir), "A file you make up")
})

test_that("irw_build() builds, verifies and returns the table", {
  local_recipes()
  dir <- withr::local_tempdir()
  out <- suppressMessages(irw_build("toy_ab", raw = toy_raw(), dir = dir))
  info <- attr(out, "irw_recipe")
  expect_true(info$verified)
  expect_true(info$matched)
  expect_true(info$raw_matched)
  expect_identical(nrow(out), 8L)
  expect_identical(names(out), c("id", "item", "resp"))
  # Byte order: "B_1" < "_z" < "a-1" < "b_2".
  expect_identical(unique(out$id), c("B_1", "_z", "a-1", "b_2"))
  # The other table of the source is written beside it.
  expect_true(file.exists(file.path(dir, "recipes", "toy", "toy_c.csv")))
  # Nothing leaks into the global environment.
  expect_false(exists("recipe_output", envir = globalenv(), inherits = FALSE))
  # The raw file stays, so a second build needs no `raw`.
  again <- suppressMessages(irw_build("toy_c", dir = dir))
  expect_true(attr(again, "irw_recipe")$verified)
})

test_that("the fingerprint does not depend on the collation locale", {
  local_recipes()
  dir <- withr::local_tempdir()
  for (loc in c("C", "en_US.UTF-8")) {
    old <- Sys.getlocale("LC_COLLATE")
    ok <- suppressWarnings(Sys.setlocale("LC_COLLATE", loc))
    if (!nzchar(ok)) next
    out <- suppressMessages(irw_build("toy_ab", raw = toy_raw(), dir = dir))
    Sys.setlocale("LC_COLLATE", old)
    expect_true(attr(out, "irw_recipe")$matched, info = loc)
  }
})

test_that("a changed raw file warns and gives an unverified result", {
  local_recipes()
  dir <- withr::local_tempdir()
  bad <- file.path(withr::local_tempdir(), "toy.csv")
  lines <- readLines(toy_raw())
  lines[2] <- "b_2,a,0"          # one byte changed
  writeLines(lines, bad)
  expect_warning(
    expect_warning(
      out <- suppressMessages(irw_build("toy_ab", raw = bad, dir = dir)),
      "Raw file differs"),
    "differs from the published fingerprint")
  info <- attr(out, "irw_recipe")
  expect_false(info$verified)
  expect_false(info$raw_matched)
  expect_false(info$matched)
})

test_that("irw_verify() checks a data frame and the CSV a recipe wrote", {
  local_recipes()
  dir <- withr::local_tempdir()
  out <- suppressMessages(irw_build("toy_ab", raw = toy_raw(), dir = dir))
  expect_true(attr(suppressMessages(irw_verify("toy_ab", out)), "matched"))
  path <- attr(out, "irw_recipe")$path
  res <- suppressMessages(irw_verify("toy_ab", path))
  expect_true(attr(res, "matched"))
  expect_setequal(res$check, c("rows", "ids", "items", "resp_sum", "resp_na", "sha256"))
  # Row order does not matter for a data frame; content does.
  expect_true(attr(suppressMessages(irw_verify("toy_ab", out[nrow(out):1, ])), "matched"))
  out$resp[1] <- 9
  res <- suppressMessages(irw_verify("toy_ab", out))
  expect_false(attr(res, "matched"))
  expect_false(res$ok[res$check == "resp_sum"])
})

test_that("irw_verify() explains a hash-only mismatch on a data frame", {
  local_recipes()
  dir <- withr::local_tempdir()
  out <- suppressMessages(irw_build("toy_ab", raw = toy_raw(), dir = dir))
  out$resp <- as.character(out$resp)   # same values, different type
  expect_message(irw_verify("toy_ab", out), "column types")
})

test_that("irw_fetch()'s not-found names the recipe for a recipe table", {
  local_recipes()
  msg <- irw:::.irw_recipe_fetch_message("toy_ab")
  expect_match(msg, 'irw_build("toy_ab")', fixed = TRUE)
  expect_match(msg, "test fixture")
  expect_true(irw:::.irw_is_recipe_table("toy_ab"))
  expect_false(irw:::.irw_is_recipe_table("environment_ltm"))
})

test_that("an unreachable recipe list never breaks a not-found", {
  local_recipes()
  withr::local_options(irw.recipes_base = file.path(tempdir(), "no-such-folder"))
  expect_false(irw:::.irw_is_recipe_table("toy_ab"))
})

test_that("a recipe that calls a missing package stops before running", {
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(c("# uses notapkg::x in a comment only", "x <- notarealpkg123::f()"), f)
  expect_error(irw:::.irw_recipe_check_packages(f), "notarealpkg123")
})

test_that("a table the recipe skipped is an error naming its raw folder", {
  local_recipes()
  dir <- withr::local_tempdir()
  base <- withr::local_tempdir()
  file.copy(list.files(test_path("fixtures", "recipes"), full.names = TRUE), base)
  m <- read.csv(file.path(base, "manifest.csv"), colClasses = "character")
  m[3, ] <- m[2, ]; m$table[3] <- "toy_never"
  write.csv(m, file.path(base, "manifest.csv"), row.names = FALSE)
  withr::local_options(irw.recipes_base = base)
  expect_error(suppressMessages(irw_build("toy_never", raw = toy_raw(), dir = dir)),
               "did not build 'toy_never'")
})
