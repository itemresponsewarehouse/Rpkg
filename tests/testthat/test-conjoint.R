test_that("conj is a known source", {
  expect_identical(irw:::.irw_resolve_source("conj"), "conj")
  expect_identical(irw:::.irw_single_datasource_cache_key("conj"), "conj_datasource")
  expect_true(grepl("^irw_conjoint:", irw:::.irw_datasource_specs$conj[[1]]$dataset))
})

test_that("irw_table_sets() points conj users to irw_conj_long()", {
  expect_error(irw_table_sets("x", source = "conj"), "irw_conj_long")
})

test_that("irw_save_bibtex(source = \"conj\") reads conj_biblio", {
  local_mocked_bindings(
    .fetch_conj_biblio_table = function() tibble::tibble(
      table = "kreps_2020_covid_vaccine", BibTex = "@article{Kreps2020, title={Vaccine}}",
      DOI__for_paper_ = NA_character_),
    .fetch_biblio_table = function() stop("read the core biblio"),
    .fetch_redivis_table = function(...) TRUE)
  f <- withr::local_tempfile(fileext = ".bib")
  out <- suppressMessages(irw_save_bibtex("kreps_2020_covid_vaccine", output_file = f, source = "conj"))
  expect_identical(out, "@article{kreps_2020_covid_vaccine, title={Vaccine}}")
})

test_that("the conj metadata fetcher reads conj_metadata, filtered to live tables", {
  local_irw_binding(".irw_env", new.env())
  read <- character()
  local_mocked_bindings(
    .irw_open_meta_dataset = function() list(
      properties = list(version = list(tag = "v37.1")),
      table = function(name) { read <<- c(read, name)
        list(to_tibble = function() tibble::tibble(table = c("kreps_2020_covid_vaccine", "gone_2020")))}),
    .irw_filter_rows_to_live_tables = function(df, source) {
      expect_identical(source, "conj"); df[df$table != "gone_2020", ] })
  m <- irw:::.fetch_conj_metadata_table()
  expect_identical(read, "conj_metadata")
  expect_identical(m$table, "kreps_2020_covid_vaccine")
})

test_that("irw_metadata(source = \"conj\") dispatches to the conj fetcher", {
  local_mocked_bindings(.fetch_conj_metadata_table = function() tibble::tibble(table = "x"))
  expect_identical(irw_metadata(source = "conj")$table, "x")
})

test_that("irw_info() on a conj table reads conj_biblio", {
  local_mocked_bindings(
    .fetch_redivis_table = function(...) structure(
      list(properties = list(numRows = 10, numBytes = 2048, variableCount = 5, url = "u")),
      dataset_version = "v2.0"),
    .irw_table_variable_names = function(...) c("id", "task"),
    .fetch_conj_biblio_table = function() tibble::tibble(
      table = "kreps_2020_covid_vaccine", DOI__for_paper_ = "10.1/x", URL__for_data_ = "d",
      Derived_License = "CC0 1.0", Custom_License_Terms = NA_character_,
      Description = "Vaccine conjoint", Reference_x = "Kreps et al. (2020)"),
    .fetch_biblio_table = function() stop("read the core biblio"))
  msgs <- capture_messages(irw_info("kreps_2020_covid_vaccine", source = "conj"))
  expect_true(any(grepl("Vaccine conjoint", msgs)))
  expect_true(any(grepl("CC0 1.0", msgs)))
  expect_false(any(grepl("No bibliography row", msgs)))
})

fake_conj_meta <- function() tibble::tibble(
  table = c("a_us_choice", "b_pooled_both", "c_gb_rating", "d_named"),
  n_respondents = c(300, 18000, 900, 2000), n_attributes = c(4, 9, 6, 11),
  outcomes = c("choice", "choice;rating", "rating", "choice_neighbor;rating_neighbor"),
  country = c("US", "AT;DE;GB", "GB", "TR"),
  domain = c("candidate_choice", "immigration_asylum", "health_covid;consumer_products",
             "social_identity_interpersonal"),
  choice_object = c("person", "person", "product_service", "person"),
  levels_labelled = c("full", "partial", "full", "none"))
fake_conj_bib <- function() tibble::tibble(
  table = c("a_us_choice", "b_pooled_both", "c_gb_rating", "d_named"),
  Derived_License = c("CC0 1.0", "CC0 1.0", "CC BY 4.0", "CC0 1.0"))

test_that("irw_filter(source = \"conj\") filters on its design metadata", {
  local_mocked_bindings(.fetch_conj_metadata_table = fake_conj_meta,
                        .fetch_conj_biblio_table = fake_conj_bib)
  f <- function(...) suppressMessages(irw_filter(source = "conj", ...))
  expect_identical(f(), c("a_us_choice", "b_pooled_both", "c_gb_rating", "d_named"))
  expect_identical(f(outcome = "rating"), c("b_pooled_both", "c_gb_rating", "d_named"))
  expect_identical(f(outcome = c("choice", "rating")), c("b_pooled_both", "d_named"))
  expect_identical(f(country = "gb"), c("b_pooled_both", "c_gb_rating"))
  expect_identical(f(n_respondents = c(1000, Inf)), c("b_pooled_both", "d_named"))
  expect_identical(f(n_attributes = 9), "b_pooled_both")
  expect_identical(f(license = "CC BY 4.0"), "c_gb_rating")
  expect_identical(f(country = "US", outcome = "rating"), character(0))
  expect_error(f(outcome = "vote"), "choice")
})

test_that("irw_filter(source = \"conj\") filters on the topic tags", {
  local_mocked_bindings(.fetch_conj_metadata_table = fake_conj_meta,
                        .fetch_conj_biblio_table = fake_conj_bib)
  f <- function(...) suppressMessages(irw_filter(source = "conj", ...))
  expect_identical(f(domain = "immigration_asylum"), "b_pooled_both")
  # a secondary domain counts, and any of several values matches
  expect_identical(f(domain = "consumer_products"), "c_gb_rating")
  expect_identical(f(domain = c("candidate_choice", "Health_Covid")), c("a_us_choice", "c_gb_rating"))
  expect_identical(f(choice_object = "person"), c("a_us_choice", "b_pooled_both", "d_named"))
  expect_identical(f(domain = "candidate_choice", choice_object = "product_service"), character(0))
  expect_identical(f(domain = "health_covid", outcome = "rating", country = "GB"), "c_gb_rating")
  # a value no table carries is an error naming the vocabulary, not an empty match
  expect_error(f(domain = "immigration"), "immigration_asylum")
  expect_error(f(choice_object = "people"), "product_service")
  expect_error(f(domain = 3), "character")
  expect_error(irw_filter(domain = "health_covid"), "only available when `source = \"conj\"`")
})

test_that("the topic-tag filters explain an irw_meta release without the columns", {
  old <- function() fake_conj_meta()[, setdiff(names(fake_conj_meta()), c("domain", "choice_object"))]
  local_mocked_bindings(.fetch_conj_metadata_table = old, .fetch_conj_biblio_table = fake_conj_bib)
  expect_error(irw_filter(source = "conj", domain = "health_covid"), "no 'domain' column")
  expect_identical(suppressMessages(irw_filter(source = "conj", country = "US")), "a_us_choice")
})

test_that("irw_filter(source = \"conj\") filters on levels_labelled (#3474)", {
  local_mocked_bindings(.fetch_conj_metadata_table = fake_conj_meta,
                        .fetch_conj_biblio_table = fake_conj_bib)
  f <- function(...) suppressMessages(irw_filter(source = "conj", ...))
  expect_identical(f(levels_labelled = "full"), c("a_us_choice", "c_gb_rating"))
  expect_identical(f(levels_labelled = c("partial", "NONE")), c("b_pooled_both", "d_named"))
  expect_identical(f(levels_labelled = "full", outcome = "choice"), "a_us_choice")
  expect_error(f(levels_labelled = "text"), "full")
  expect_error(f(levels_labelled = TRUE), "full")
  expect_error(irw_filter(levels_labelled = "full"), "only available when `source = \"conj\"`")
  old <- function() fake_conj_meta()[, setdiff(names(fake_conj_meta()), "levels_labelled")]
  local_mocked_bindings(.fetch_conj_metadata_table = old)
  expect_error(f(levels_labelled = "full"), "no 'levels_labelled' column")
})

test_that("conj filters and other sources' filters do not cross", {
  local_mocked_bindings(.fetch_conj_metadata_table = fake_conj_meta,
                        .fetch_conj_biblio_table = fake_conj_bib)
  expect_error(irw_filter(source = "conj", n_items = c(5, 10)), "not available for `source = \"conj\"`")
  expect_error(irw_filter(source = "conj", construct_type = "x"), "not available for `source = \"conj\"`")
  expect_error(irw_filter(country = "US"), "only available when `source = \"conj\"`")
  expect_error(irw_filter(source = "comp", outcome = "choice"), "only available when `source = \"conj\"`")
})

test_that("irw_license_options(source = \"conj\") reads conj_biblio", {
  local_mocked_bindings(.fetch_conj_biblio_table = fake_conj_bib)
  lo <- irw_license_options(source = "conj")
  expect_identical(lo$license[1], "CC0 1.0")
  expect_identical(lo$count[1], 3L)
})

conj_df <- function() {
  data.frame(id = rep(1:2, each = 4), task = rep(c(1, 1, 2, 2), 2), profile = rep(1:2, 4),
             choice = c(1, 0, 0, 1, 1, 0, 0, 0), rating = c(5, 3, NA, 6, 7, 2, 4, 4),
             attr_party = rep(c("Democrat", "Republican"), 4), cov_age = rep(c(30, 40), each = 4),
             stringsAsFactors = FALSE)
}

test_that("irw_conj_long stacks outcomes into id/item/resp", {
  long <- irw_conj_long(conj_df())
  expect_identical(names(long)[1:5], c("id", "item", "resp", "trial_task", "trial_profile"))
  expect_true(all(c("trial_attr_party", "cov_age") %in% names(long)))
  expect_equal(sum(long$item == "choice"), 8L)
  expect_equal(sum(long$item == "rating"), 7L)       # the NA rating is dropped
  expect_false(any(duplicated(long[, c("id", "item", "trial_task", "trial_profile")])))
})

test_that("irw_conj_long keeps named extra outcomes and can select outcomes", {
  d <- conj_df(); d$choice_effective <- d$choice
  expect_setequal(unique(irw_conj_long(d)$item), c("choice", "rating", "choice_effective"))
  expect_identical(unique(irw_conj_long(d, outcomes = "rating")$item), "rating")
  expect_error(irw_conj_long(d, outcomes = "resp"), "Not outcome columns")
  expect_error(irw_conj_long(d[, -3]), "missing profile")
})

conj_levels_df <- function() {
  # respondent 2 opts out of task 2; respondent 3 answers nothing
  d <- conj_df(); d$trial_arm <- rep(c("a", "a", "b", "b"), 2)
  skipped <- d[d$id == 1, ]; skipped$id <- 3; skipped$cov_age <- NA
  skipped$choice <- NA; skipped$rating <- NA
  rbind(d, skipped)
}

test_that("irw_conj_respondents gives one row per id and refuses a varying covariate", {
  r <- irw_conj_respondents(conj_levels_df())
  expect_identical(names(r), c("id", "cov_age"))
  expect_equal(r$cov_age, c(30, 40, NA))
  d <- conj_df()
  expect_identical(names(irw_conj_respondents(d[names(d) != "cov_age"])), "id")
  d$cov_age <- 1:8
  expect_error(irw_conj_respondents(d), "Not constant within id: cov_age")
  d$cov_age <- c(NA, 30, 30, 30, 40, 40, 40, 40)
  expect_error(irw_conj_respondents(d), "Not constant within id: cov_age")
})

test_that("irw_conj_tasks summarises each task", {
  t <- irw_conj_tasks(conj_levels_df())
  expect_identical(names(t), c("id", "task", "trial_arm", "n_profiles", "answered", "chosen", "optout"))
  expect_equal(t$n_profiles, rep(2, 6))
  expect_identical(t$answered, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(t$chosen, c(1L, 2L, 1L, NA, NA, NA))
  expect_identical(t$optout, c(FALSE, FALSE, FALSE, TRUE, NA, NA))
  d <- conj_df(); d$trial_arm <- rep(c("a", "b"), 4)
  expect_error(irw_conj_tasks(d), "Not constant within task: trial_arm")
  d <- conj_df(); d$choice <- 1
  expect_error(irw_conj_tasks(d), "more than one chosen profile")
})

test_that("irw_conj_tasks names each choice and prefers the stored opt-out flag", {
  d <- conj_levels_df(); names(d)[names(d) == "choice"] <- "choice_vote"
  expect_true(all(c("chosen_vote", "optout_vote") %in% names(irw_conj_tasks(d))))
  # a "both" answer: 0 on every profile, but the table says it is not an opt-out
  d$trial_optout_vote <- c(rep(0, 8), rep(NA, 4))
  expect_identical(irw_conj_tasks(d)$optout_vote, c(rep(FALSE, 4), NA, NA))
  d <- conj_df(); r <- irw_conj_tasks(d[names(d) != "choice"])
  expect_false(any(c("chosen", "optout") %in% names(r)))
  expect_true(all(r$answered))
})

test_that("the three conjoint levels join back to the stored table", {
  d <- conj_levels_df(); p <- irw_conj_profiles(d)
  expect_false(any(grepl("^(cov|trial)_", names(p))))
  back <- merge(merge(p, irw_conj_tasks(d), by = c("id", "task")), irw_conj_respondents(d), by = "id")
  back <- back[order(back$id, back$task, back$profile), names(d)]
  d <- d[order(d$id, d$task, d$profile), ]
  rownames(back) <- rownames(d) <- NULL
  expect_equal(back, d)
})

test_that("the conjoint level helpers refuse other tables", {
  for (f in list(irw_conj_respondents, irw_conj_tasks, irw_conj_profiles)) {
    expect_error(f(conj_df()[, -3]), "missing profile")
    expect_error(f(rbind(conj_df(), conj_df())), "repeated")
  }
})

# conj is a shard list (irw_conjoint is near Redivis' 1000-table cap), with the
# same semantics as core: every shard is opened, an unreleased one is skipped
# with a warning, and lookups search newest-first.

local_two_conj_shards <- function(env = parent.frame()) {
  specs <- irw:::.irw_datasource_specs
  specs$conj <- list(
    list(user = "datapages", dataset = "irw_conjoint:5wjx"),
    list(user = "datapages", dataset = "irw_conjoint_2:zzzz")
  )
  local_irw_binding(".irw_datasource_specs", specs, env = env)
  withr::defer(suppressWarnings(rm(
    list = c("conj_datasource", "conj_datasource_fingerprint"), envir = irw:::.irw_env
  )), envir = env)
}

test_that(".initialize_datasource(\"conj\") opens every conj shard, cached, searched newest-first", {
  local_two_conj_shards()
  opened <- character(0)
  local_mocked_bindings(
    .irw_open_dataset = function(spec) { opened <<- c(opened, spec$dataset); spec$dataset }
  )
  ds <- irw:::.initialize_datasource("conj")
  expect_equal(ds, list("irw_conjoint:5wjx", "irw_conjoint_2:zzzz"))
  expect_equal(irw:::.irw_order_datasources(ds, "conj"),
               list("irw_conjoint_2:zzzz", "irw_conjoint:5wjx"))
  irw:::.initialize_datasource("conj")
  expect_length(opened, 2L)   # second call served from the session cache
})

test_that("an unreleased conj shard is skipped with a warning rather than failing every lookup", {
  local_two_conj_shards()
  local_mocked_bindings(
    .irw_open_dataset = function(spec) {
      if (grepl("_2", spec$dataset, fixed = TRUE)) {
        stop("[403 insufficient_scope] missing the required scope(s): data.edit")
      }
      spec$dataset
    }
  )
  expect_warning(ds <- irw:::.initialize_datasource("conj"), "unavailable IRW datasource")
  expect_equal(ds, list("irw_conjoint:5wjx"))
})

test_that("irw_list_tables(source = \"conj\") flags a table name present in two shards", {
  fake_ds <- function(names) {
    list(list_tables = function() lapply(names, function(n)
      list(name = n, properties = list(numRows = 10, variableCount = 5))))
  }
  local_mocked_bindings(
    .initialize_datasource = function(source = "core", ...) {
      list(fake_ds(c("alpha_2024", "shared_2025")), fake_ds(c("shared_2025", "zeta_2026")))
    }
  )
  expect_warning(out <- irw_list_tables(source = "conj"),
                 "appear in more than one conj shard: shared_2025")
  expect_equal(out$name, c("alpha_2024", "shared_2025", "zeta_2026"))
  # Core keeps resolving silently to the newest copy.
  expect_silent(irw_list_tables(source = "core"))
})
