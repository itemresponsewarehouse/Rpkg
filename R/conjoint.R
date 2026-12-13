#' Convert a conjoint table to the IRW long format
#'
#' Conjoint tables (\code{source = "conj"}) have one row per respondent, task
#' and profile: \code{id}, \code{task}, \code{profile}, the outcomes
#' (\code{choice}, \code{rating}, and any \code{choice_<name>} or
#' \code{rating_<name>}), the profile's attribute levels in \code{attr_*}
#' columns, and respondent covariates in \code{cov_*}. There is no \code{item}
#' or \code{resp}, because every profile is a new random bundle of attributes.
#'
#' This function stacks the outcomes into the core layout so that tools built
#' for \code{id}/\code{item}/\code{resp} can be used: \code{item} is the name of
#' the outcome question (\code{"choice"}, \code{"rating"}, ...), \code{resp} its
#' value, and \code{task}, \code{profile} and the attributes become
#' \code{trial_} columns. Rows with a missing outcome are dropped.
#'
#' @param df A conjoint table, as returned by
#'   \code{irw_fetch(name, source = "conj")}.
#' @param outcomes Optional character vector of outcome columns to keep. Default:
#'   all of them.
#' @return A data frame with columns \code{id}, \code{item}, \code{resp},
#'   \code{trial_task}, \code{trial_profile}, \code{trial_attr_*}, and the
#'   remaining columns of \code{df}.
#' @examples
#' \dontrun{
#' d <- irw_fetch("kreps_2020_covid_vaccine", source = "conj")
#' long <- irw_conj_long(d)
#' table(long$item)
#' }
#' @export
irw_conj_long <- function(df, outcomes = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  need <- c("id", "task", "profile")
  if (!all(need %in% names(df))) {
    stop("Not a conjoint table: missing ", paste(setdiff(need, names(df)), collapse = ", "), ".",
         call. = FALSE)
  }
  all_out <- grep("^(choice|rating)(_.+)?$", names(df), value = TRUE)
  if (is.null(outcomes)) outcomes <- all_out
  bad <- setdiff(outcomes, all_out)
  if (length(bad)) stop("Not outcome columns: ", paste(bad, collapse = ", "), call. = FALSE)
  if (!length(outcomes)) stop("No outcome columns (choice, rating, ...) in this table.", call. = FALSE)

  rest <- setdiff(names(df), c(all_out, "task", "profile"))
  attrs <- grep("^attr_", rest, value = TRUE)
  others <- setdiff(rest, c("id", attrs))
  pieces <- lapply(outcomes, function(o) {
    keep <- !is.na(df[[o]])
    out <- data.frame(id = df$id[keep], item = o, resp = as.numeric(df[[o]][keep]),
                      trial_task = df$task[keep], trial_profile = df$profile[keep],
                      stringsAsFactors = FALSE)
    for (a in attrs) out[[paste0("trial_", a)]] <- df[[a]][keep]
    for (x in others) out[[x]] <- df[[x]][keep]
    out
  })
  out <- do.call(rbind, pieces)
  out <- out[order(out$id, out$trial_task, out$trial_profile, out$item), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.irw_conj_check <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  need <- c("id", "task", "profile")
  if (!all(need %in% names(df))) {
    stop("Not a conjoint table: missing ", paste(setdiff(need, names(df)), collapse = ", "), ".",
         call. = FALSE)
  }
  if (anyDuplicated(df[need])) {
    stop("Not a conjoint table: repeated id-task-profile rows.", call. = FALSE)
  }
  df
}

# One row per key with `cols`, which must not vary within it.
.irw_conj_distinct <- function(df, keys, cols, unit) {
  key <- df[keys]
  first <- !duplicated(key)
  out <- df[first, c(keys, cols), drop = FALSE]
  at <- match(do.call(paste, c(key, sep = "\r")), do.call(paste, c(key[first, , drop = FALSE], sep = "\r")))
  varies <- vapply(cols, function(v) {
    x <- df[[v]]
    y <- out[[v]][at]
    any(is.na(x) != is.na(y)) || any(x != y, na.rm = TRUE)
  }, logical(1))
  if (any(varies)) {
    stop("Not constant within ", unit, ": ", paste(cols[varies], collapse = ", "), ".", call. = FALSE)
  }
  out <- out[do.call(order, unname(as.list(out[keys]))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' The respondent, task and profile levels of a conjoint table
#'
#' A conjoint table (\code{source = "conj"}) has one row per respondent, task
#' and profile, and repeats the facts about a respondent (\code{cov_*}) and
#' about a task (\code{trial_*}) on every one of those rows. A summary of a
#' covariate computed on it therefore weights each respondent by their number of
#' rows. These functions return each level as its own table. Joining the three on
#' \code{id} and on \code{id} and \code{task} gives back the stored table.
#'
#' @details
#' \code{irw_conj_tasks()} adds a summary of each task:
#' \itemize{
#'   \item \code{n_profiles}: profile rows in the task.
#'   \item \code{answered}: \code{TRUE} if any outcome of the task was answered.
#'   \item \code{chosen} (and \code{chosen_<name>} for each
#'     \code{choice_<name>}): the number of the chosen profile, \code{NA} if none
#'     was chosen or the choice was not answered.
#'   \item \code{optout} (and \code{optout_<name>}): \code{TRUE} if the
#'     respondent took the opt-out, \code{FALSE} if they chose a profile,
#'     \code{NA} if the choice was not answered. It is the table's
#'     \code{trial_optout} (\code{trial_optout_<name>}) where there is one.
#'     Otherwise it is \code{TRUE} when the choice was answered and no profile was
#'     chosen, which in some tables can also be a skipped task or another answer,
#'     such as "both"; see the table's processing notes.
#' }
#' \code{irw_conj_respondents()} stops if a \code{cov_*} column varies within a
#' respondent, and \code{irw_conj_tasks()} if a \code{trial_*} column varies
#' within a task.
#'
#' @param df A conjoint table, as returned by
#'   \code{irw_fetch(name, source = "conj")}.
#' @return A data frame. \code{irw_conj_respondents()}: one row per \code{id},
#'   with the \code{cov_*} columns. \code{irw_conj_tasks()}: one row per
#'   \code{id} and \code{task}, with the \code{trial_*} columns and the summary
#'   columns above. \code{irw_conj_profiles()}: one row per \code{id},
#'   \code{task} and \code{profile}, with every column except \code{cov_*} and
#'   \code{trial_*}.
#' @seealso \code{\link{irw_conj_long}}
#' @examples
#' d <- data.frame(id = c(1, 1, 1, 1), task = c(1, 1, 2, 2), profile = c(1, 2, 1, 2),
#'                 choice = c(1, 0, 0, 0), attr_party = c("A", "B", "B", "A"),
#'                 attr_age = c("40", "60", "60", "40"), cov_gender = "female")
#' irw_conj_respondents(d)
#' irw_conj_tasks(d)
#' irw_conj_profiles(d)
#' @name irw_conj_levels
NULL

#' @rdname irw_conj_levels
#' @export
irw_conj_respondents <- function(df) {
  df <- .irw_conj_check(df)
  .irw_conj_distinct(df, "id", grep("^cov_", names(df), value = TRUE), "id")
}

#' @rdname irw_conj_levels
#' @export
irw_conj_tasks <- function(df) {
  df <- .irw_conj_check(df)
  keys <- c("id", "task")
  out <- .irw_conj_distinct(df, keys, grep("^trial_", names(df), value = TRUE), "task")
  outcomes <- grep("^(choice|rating)(_.+)?$", names(df), value = TRUE)
  row_task <- match(paste(df$id, df$task, sep = "\r"), paste(out$id, out$task, sep = "\r"))
  n <- nrow(out)
  count <- function(x) tabulate(row_task[x], nbins = n)
  out$n_profiles <- tabulate(row_task, nbins = n)
  out$answered <- count(rowSums(!is.na(df[outcomes])) > 0) > 0
  for (o in grep("^choice", outcomes, value = TRUE)) {
    suffix <- sub("^choice", "", o)
    v <- as.numeric(df[[o]])
    picked <- which(v == 1)
    if (anyDuplicated(row_task[picked])) stop("A task has more than one chosen profile.", call. = FALSE)
    chosen <- rep(NA_integer_, n)
    chosen[row_task[picked]] <- as.integer(df$profile[picked])
    out[[paste0("chosen", suffix)]] <- chosen
    flag <- out[[paste0("trial_optout", suffix)]]
    out[[paste0("optout", suffix)]] <- if (!is.null(flag)) {
      as.numeric(flag) == 1
    } else {
      ifelse(count(!is.na(v)) > 0, is.na(chosen), NA)
    }
  }
  out
}

#' @rdname irw_conj_levels
#' @export
irw_conj_profiles <- function(df) {
  df <- .irw_conj_check(df)
  out <- df[order(df$id, df$task, df$profile), !grepl("^(cov|trial)_", names(df)), drop = FALSE]
  rownames(out) <- NULL
  out
}
