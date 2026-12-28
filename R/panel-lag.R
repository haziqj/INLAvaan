# Two-level models of a long panel in which a lagged outcome, such as y[t-1], is
# a predictor. lavaan adds a lag column (y.lag1) to the data and fits a
# regression on it, so each lag is an earlier row of the same series. A wide
# panel, y[t in 2:4] ~ y[t-1], has one variable per occasion instead. It is an
# ordinary single-level model, and none of this applies.
is_dynamic_panel <- function(pt, lavdata) {
  lavdata@nlevels > 1L && length(lagged_outcomes(pt)) > 0L
}

lagged_outcomes <- function(pt) {
  lag <- which(!is.na(pt$lag) & pt$op == "~")
  outcomes <- c(pt$lhs[pt$op == "~"], pt$rhs[pt$op == "=~"])
  intersect(sub("\\.lag[0-9]+$", "", pt$rhs[lag]), outcomes)
}

# Methods that treat the outcome and its lag as separate variables
check_dynamic_panel <- function(int, what, hint = NULL) {
  if (is_dynamic_panel(int$partable, int$lavdata)) {
    cli_abort(
      c(
        "{what} is unavailable for a model with lagged outcomes.",
        "x" = "It would treat an outcome and its lag as separate variables,
               but they are rows of the same series.",
        "i" = hint
      ),
      class = "inlavaan_dynamic_panel",
      call = NULL
    )
  }
  invisible(NULL)
}

# The variables `vars` of a long panel, checked as lavaan checks it: `person`
# numbers the ids in order of appearance and `prev` is the position of the same
# person's previous occasion (NA without one). `rows` are the rows of `data` in
# use, `labels` the ids.
panel_series <- function(data, panel, vars, arg = "data") {
  panel <- unlist(panel)
  if (any(nzchar(names(panel)))) {
    panel <- panel[match(c("id", "time"), tolower(names(panel)))]
  }
  d <- as.data.frame(data)
  absent <- setdiff(c(panel[1:2], vars), names(d))
  if (length(absent)) {
    cli_abort("{.arg {arg}} must have the column{?s} {.field {absent}}.")
  }
  id <- d[[panel[[1L]]]]
  time <- d[[panel[[2L]]]]
  if (is.factor(time)) {
    time <- as.character(time)
  }
  rows <- which(!is.na(id) & !is.na(time))
  time <- suppressWarnings(as.numeric(time[rows]))
  whole <- is.finite(time) & time >= 0 & time <= .Machine$integer.max
  if (!all(whole & time == round(time))) {
    cli_abort("{.field {panel[[2L]]}} must contain non-negative integers.")
  }
  labels <- unique(id[rows])
  person <- match(id[rows], labels)
  key <- paste(person, time)
  if (anyDuplicated(key)) {
    cli_abort("{.arg {arg}} must have at most one row per person and time.")
  }
  values <- as.matrix(d[rows, vars, drop = FALSE])
  if (!is.numeric(values) || any(is.infinite(values))) {
    cli_abort(
      "The outcomes in {.arg {arg}} must be numeric and finite or missing."
    )
  }
  rownames(values) <- NULL
  list(
    person = person,
    labels = labels,
    time = time,
    values = values,
    prev = match(paste(person, time - 1), key),
    rows = rows,
    dropped = nrow(d) - length(rows)
  )
}

# The last complete scores of each person, from which forecasts start
panel_last <- function(series) {
  seen <- which(stats::complete.cases(series$values))
  seen <- seen[order(series$person[seen], -series$time[seen])]
  seen <- seen[!duplicated(series$person[seen])]
  list(
    labels = series$labels[series$person[seen]],
    time = series$time[seen],
    y = series$values[seen, , drop = FALSE]
  )
}

# A person has a gap if an occasion between their first and last rows is missing
# or incomplete.
panel_has_gaps <- function(series) {
  seen <- stats::complete.cases(series$values)
  n <- tabulate(series$person[seen], length(series$labels))
  span <- tapply(series$time, series$person, function(x) diff(range(x)) + 1)
  any(n < span)
}

# The likelihood conditions on the first score of each series, and on the first
# after a gap, as if it said nothing about the person's usual level. The lagged
# slope then takes up part of the differences between people. The bias fades as
# the series get longer. In simulations with 100 people it was over one
# posterior SD in most settings below these limits, and small above them.
warn_short_series <- function(pt, data, panel) {
  s <- panel_series(data, panel, lagged_outcomes(pt))
  seen <- stats::complete.cases(s$values)
  used <- seen & seen[s$prev] %in% TRUE
  starts <- used & !used[s$prev] %in% TRUE
  n <- tabulate(s$person[used], length(s$labels))
  n_med <- stats::median(n[n > 0L])
  run <- sum(used) / sum(starts)
  if (n_med >= 15 && run >= 4) {
    return(invisible(NULL))
  }
  cli_warn(
    c(
      "The lagged slopes may be too large, because the series are
       {if (n_med < 15) 'short' else 'often interrupted'}.",
      "i" = "The median person has {n_med} transition{?s} between consecutive
             occasions, in unbroken runs of {format(run, digits = 2)} on
             average.",
      "i" = "The bias is small with 15 transitions or more per person and few
             gaps."
    ),
    class = "inlavaan_short_series"
  )
}

# lavaan scales an outcome and its lag column by their own standard deviations.
check_panel_std_ov <- function(fit0) {
  if (isTRUE(fit0@Options$std.ov)) {
    cli_abort(
      c(
        "{.code std.ov = TRUE} is unavailable with lagged outcomes, because it
         would scale an outcome and its lag differently.",
        "i" = "Standardise the series before fitting."
      ),
      class = "inlavaan_dynamic_panel"
    )
  }
}

# lavaan cannot build a long panel from a parameter table, which has no level
# blocks and names the lag column instead of y[t-1].
abort_panel_table <- function() {
  cli_abort(
    c(
      "{.code ==} constraints and {.arg wiggle} are unavailable with lagged
       panel variables.",
      "i" = "Give equal parameters the same label. To fix a path, write its
             value in the model, for example {.code 0*y[t-1]}."
    ),
    class = "inlavaan_panel_table"
  )
}
