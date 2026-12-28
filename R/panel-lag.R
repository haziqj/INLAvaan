# Two-level models of a long panel in which an outcome is in the model at more
# than one occasion, such as y ~ y[t-1]. lavaan adds a lag column (y.lag1) to
# the data and fits a regression on it, so each lag is an earlier row of the
# same series. A wide panel, y[t in 2:4] ~ y[t-1], has one variable per occasion
# instead. It is an ordinary single-level model, and none of this applies.
is_dynamic_panel <- function(pt, lavdata) {
  lavdata@nlevels > 1L && length(lagged_outcomes(pt)) > 0L
}

# The outcomes at two occasions or more. A lag or a lead of a covariate alone is
# an ordinary predictor.
lagged_outcomes <- function(pt) {
  if (all(is.na(pt$lag))) {
    return(character())
  }
  path <- pt$op == "~"
  loading <- pt$op == "=~"
  cov <- pt$op == "~~" & pt$user == 1L
  outcomes <- c(pt$lhs[path | cov], pt$rhs[loading | cov])
  v <- panel_shifts(c(outcomes, pt$rhs[path]))
  often <- v$base[duplicated(v$base)]
  intersect(often, v$base[v$name %in% outcomes])
}

# lavaan names y[t-1] y.lag1 and y[t+1] y.lead1. The variable and the shift in
# time of each distinct name.
panel_shifts <- function(names) {
  names <- unique(names)
  pattern <- "^(.*)\\.(lag|lead)([0-9]+)$"
  moved <- grepl(pattern, names)
  shift <- integer(length(names))
  shift[moved] <- as.integer(sub(pattern, "\\3", names[moved]))
  back <- grepl("\\.lag[0-9]+$", names)
  shift[back] <- -shift[back]
  data.frame(name = names, base = sub(pattern, "\\1", names), shift = shift)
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

# The rows of a long panel, checked as lavaan checks it: `person` numbers the
# ids in order of appearance, `labels` holds the ids, and `rows` are the rows of
# `data` in use. `at(k)` gives the position of the same person's row k time
# units later (earlier for a negative k), or NA without one.
panel_index <- function(data, panel, vars, arg = "data") {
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
  list(
    data = d[rows, , drop = FALSE],
    person = person,
    labels = labels,
    time = time,
    rows = rows,
    dropped = nrow(d) - length(rows),
    at = function(k) match(paste(person, time + k), key)
  )
}

# The outcomes `vars` of a long panel, with `prev` the position of the same
# person's previous occasion
panel_series <- function(data, panel, vars, arg = "data") {
  index <- panel_index(data, panel, vars, arg)
  values <- as.matrix(index$data[vars])
  if (!is.numeric(values) || any(is.infinite(values))) {
    cli_abort(
      "The outcomes in {.arg {arg}} must be numeric and finite or missing."
    )
  }
  rownames(values) <- NULL
  c(
    index[c("person", "labels", "time", "rows", "dropped")],
    list(values = values, prev = index$at(-1))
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
warn_short_series <- function(pt, vars, data, panel) {
  index <- panel_index(data, panel, character())
  # A transition is a row where all the level-1 variables `vars` are observed,
  # each at its own occasion.
  v <- panel_shifts(vars)
  v <- v[v$base %in% names(index$data), ]
  used <- rep(TRUE, length(index$person))
  for (j in seq_len(nrow(v))) {
    seen <- !is.na(index$data[[v$base[j]]])
    used <- used & seen[index$at(v$shift[j])] %in% TRUE
  }
  if (!any(used)) {
    return(invisible(NULL))
  }
  # The shortest lag of an outcome links a transition to the one before.
  w <- v[v$base %in% lagged_outcomes(pt), ]
  lag <- min(1e9, unlist(tapply(w$shift, w$base, function(s) diff(sort(s)))))
  starts <- used & !used[index$at(-lag)] %in% TRUE
  n <- tabulate(index$person[used], length(index$labels))
  n_med <- stats::median(n[n > 0L])
  run <- sum(used) / sum(starts)
  if (n_med >= 15 && run >= 4) {
    return(invisible(NULL))
  }
  cli_warn(
    c(
      "The lagged slopes may be too large, because the series are
       {if (n_med < 15) 'short' else 'often interrupted'}.",
      "i" = "The median person has {n_med} transition{?s}, in unbroken runs of
             {format(run, digits = 2)} on average.",
      "i" = "The bias is small with 15 transitions or more per person and few
             gaps."
    ),
    class = "inlavaan_short_series"
  )
}

# lavaan only says that a variable has no values when no lag is found.
check_panel_step <- function(e) {
  if (grepl("only missings", conditionMessage(e), fixed = TRUE)) {
    cli_abort(
      c(
        "A variable of the model has no values or does not vary.",
        "i" = "{.code y[t-1]} is the score one unit of the time variable
               earlier. If no scores are one unit apart, number the occasions
               or use a longer lag, such as {.code y[t-2]}."
      ),
      class = "inlavaan_panel_step",
      call = NULL
    )
  }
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
