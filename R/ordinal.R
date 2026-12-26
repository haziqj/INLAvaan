# This version of INLAvaan fits continuous data, and factor models whose items
# are all binary (see R/binary-model.R). Any other fit with ordinal data stops,
# on every route by which lavaan reads an observed variable as ordinal: an
# ordered factor in the data, the argument `ordered`, thresholds (`|`) in the
# model, sample thresholds (`sample.th`), and an estimator for ordinal data.

# lavaan's estimators for ordinal or binary data, in upper case
ordinal_estimators <- c(
  "PML",
  "MML",
  "DWLS",
  "WLSM",
  "WLSMV",
  "WLSMVS",
  "ULSM",
  "ULSMV",
  "ULSMVS",
  "CATML"
)

# The rows of the model as a table with columns lhs, op and rhs, from lavaan
# syntax, a parameter table or a lavaan fit, or NULL when the syntax does not
# parse. lavaan reports a syntax error itself, later.
model_rows <- function(model) {
  tab <- NULL
  if (inherits(model, "lavaan")) {
    tab <- model@ParTable
  } else if (is.character(model)) {
    # Positional arguments: their names differ across lavaan versions
    tab <- tryCatch(
      suppressWarnings(lavaan::lavParseModelString(
        paste(model, collapse = "\n"),
        TRUE,
        "old"
      )),
      error = function(e) NULL
    )
  } else if (is.list(model)) {
    tab <- model
  }
  if (is.null(tab$lhs) || is.null(tab$op) || is.null(tab$rhs)) {
    return(NULL)
  }
  list(
    lhs = as.character(tab$lhs),
    op = as.character(tab$op),
    rhs = as.character(tab$rhs)
  )
}

# The names in `...` as R matches them to the arguments of lavaan(). R
# completes a unique abbreviation of an argument that comes before lavaan's own
# `...`, so that `ord` reaches lavaan as `ordered`. The model functions of
# lavaan, such as cfa(), have a subset of these arguments and pass the others
# on to lavaan().
lavaan_arg_names <- function(nms) {
  if (length(nms) == 0L) {
    return(character(0))
  }
  formal_names <- names(formals(lavaan::lavaan))
  n_before <- match("...", formal_names, nomatch = length(formal_names) + 1L)
  formal_names <- formal_names[seq_len(n_before - 1L)]
  hit <- pmatch(nms, formal_names, duplicates.ok = TRUE)
  nms[!is.na(hit)] <- formal_names[hit[!is.na(hit)]]
  nms
}

# Returns TRUE for a factor model of binary items, and FALSE for continuous
# data. Stop before lavaan builds the model when it has any other ordinal
# variable, or an estimator other than ML. The check comes first because
# lavaan itself stops on some of these routes (with `estimator = "ML"`, with
# two levels, or with `missing = "ml"`), with a message that points to its own
# estimators for ordinal data. The arguments are those of `...`, under any of
# the spellings that lavaan reads, also abbreviated.
check_ordinal_args <- function(
  model,
  data,
  lavargs,
  call = sys.call(sys.parent())
) {
  keys <- arg_key(lavaan_arg_names(names(lavargs)))
  arg <- function(name) {
    hit <- which(keys %in% name)
    if (length(hit) > 0L) lavargs[[hit[1L]]]
  }
  # The rows of the model, and those of a parameter table that lavaan reads in
  # place of the model.
  tabs <- list(
    model_rows(model),
    model_rows(arg(c("slotpartable", "slot.par.table")))
  )
  rows <- lapply(c(lhs = "lhs", op = "op", rhs = "rhs"), function(col) {
    as.character(unlist(lapply(tabs, `[[`, col)))
  })
  in_model <- rows$op %in% c("=~", "<~", "~", "~~", "~1", "|", "~*~")
  model_vars <- unique(c(rows$lhs[in_model], rows$rhs[in_model]))
  th_vars <- unique(rows$lhs[rows$op == "|"])

  data_vars <- character(0)
  if (is.data.frame(data)) {
    is_ord <- vapply(data, is.ordered, logical(1))
    data_vars <- intersect(model_vars, names(data)[is_ord])
  }
  # The ordered factors that the model uses only as predictors, which a fit can
  # use by their codes.
  outcome_vars <- c(
    rows$lhs[rows$op %in% c("~", "|")],
    rows$rhs[rows$op %in% c("=~", "<~")]
  )
  cov_vars <- setdiff(
    intersect(data_vars, rows$rhs[rows$op == "~"]),
    outcome_vars
  )
  ordered <- arg("ordered")
  all_ordered <- isTRUE(ordered)
  arg_vars <- character(0)
  if (is.character(ordered)) {
    arg_vars <- ordered[!is.na(ordered) & nzchar(ordered)]
    if (any(arg_vars %in% model_vars)) {
      arg_vars <- intersect(arg_vars, model_vars)
    }
  }
  has_th <- !is.null(arg("sample.th"))
  estimator <- arg("estimator")
  if (!is.null(estimator)) {
    estimator <- as.character(estimator)[1L]
  }
  est <- toupper(estimator)
  est_ordinal <- isTRUE(est %in% ordinal_estimators)

  bullets <- c(
    if (length(data_vars) > 0L) {
      c(
        "x" = "{.var {data_vars}} {?is an ordered factor/are ordered factors}
               in {.arg data}."
      )
    },
    if (length(cov_vars) > 0L) {
      c(
        "i" = "To use {.var {cov_vars}} by {?its/their} codes, convert
               {?it/them} with {.fn as.numeric} before the fit."
      )
    },
    if (all_ordered) {
      c("x" = "{.code ordered = TRUE} makes every observed variable ordinal.")
    },
    if (length(arg_vars) > 0L) {
      c("x" = "{.arg ordered} names {.var {arg_vars}}.")
    },
    if (length(th_vars) > 0L) {
      c("x" = "The model gives thresholds ({.code |}) for {.var {th_vars}}.")
    },
    if (has_th) {
      c(
        "x" = "{.arg sample.th} gives sample thresholds, which only ordinal
               variables have."
      )
    }
  )
  if (length(bullets) > 0L) {
    # A factor model of binary items is fitted by its full-information
    # likelihood, with no estimator given or under the names "ML" and "MML".
    env <- environment()
    own_est <- length(est) == 0L || est %in% c("ML", "MML", "DEFAULT")
    if (!has_th && own_est) {
      marked <- if (all_ordered) {
        rows$rhs[rows$op == "=~"]
      } else {
        c(data_vars, arg_vars, th_vars)
      }
      no_fit <- binary_refusals(
        rows,
        data,
        marked,
        arg,
        env,
        is_syntax = is.character(model)
      )
      if (length(no_fit) == 0L) {
        return(TRUE)
      }
      bullets <- c(bullets, no_fit)
    }
    if (!own_est && !est_ordinal) {
      bullets <- c(
        bullets,
        "x" = "{.code estimator = \"{estimator}\"} is not supported. Leave out
               {.arg estimator}."
      )
    }
    if (est_ordinal && !identical(est, "MML")) {
      bullets <- c(
        bullets,
        "x" = "{.code estimator = \"{estimator}\"} is an estimator that lavaan
               uses for ordinal data."
      )
    }
    abort_ordinal(bullets, call = call)
  }
  # An estimator that lavaan uses for ordinal data, with no other sign of such
  # data. lavaan fits continuous data with some of these estimators too, so the
  # error has the classes of both refusals.
  if (est_ordinal) {
    cli_abort(
      c(
        "INLAvaan is a Bayesian method with the normal likelihood, so
         {.code estimator = \"{estimator}\"} is not supported.",
        "i" = "If the data are continuous, leave out {.arg estimator}.",
        "i" = "For binary items, leave out {.arg estimator} too, and name the
               items in {.arg ordered}."
      ),
      class = c("inlavaan_ordinal", "inlavaan_estimator"),
      call = call
    )
  }
  # lavaan reads "default" as ML for continuous data. check_ordinal_fit() stops
  # any other choice.
  if (length(est) > 0L && !est %in% c("ML", "DEFAULT")) {
    cli_abort(
      c(
        "INLAvaan is a Bayesian method with the normal likelihood, so
         {.code estimator = \"{estimator}\"} is not supported.",
        "i" = "Leave out {.arg estimator}. INLAvaan sets its own estimation."
      ),
      class = "inlavaan_estimator",
      call = call
    )
  }
  invisible(FALSE)
}

# The same check on the model that lavaan built, for a route that
# check_ordinal_args() does not see, such as the stored data or options of a
# lavaan fit given in place of the data or the options.
check_ordinal_fit <- function(fit0, call = sys.call(sys.parent())) {
  ov <- fit0@Data@ov
  vars <- union(
    lavaan::lavNames(fit0, "ov.ord"),
    ov$name[ov$type %in% "ordered"]
  )
  if (length(vars) > 0L) {
    abort_ordinal(
      c("x" = "lavaan reads {.var {vars}} as ordinal."),
      call = call
    )
  }
  # lavaan's flag of ordinal data, which lavaan 0.7 renamed
  opts <- fit0@Options
  if (
    isTRUE(fit0@Model@categorical) ||
      isTRUE(opts$.categorical) ||
      isTRUE(opts$categorical)
  ) {
    abort_ordinal(
      c("x" = "lavaan reads the model as one for ordinal data."),
      call = call
    )
  }
  if (fit0@Model@estimator != "ML") {
    # nocov start
    cli_abort(
      c(
        "lavaan chose the {.val {fit0@Model@estimator}} estimator, and INLAvaan
         uses the normal likelihood only.",
        "i" = "Leave out the arguments that ask for another estimator, or fit
               the model with {.pkg lavaan} or {.pkg blavaan}."
      ),
      class = "inlavaan_estimator",
      call = call
    )
  } # nocov end
  invisible(NULL)
}

# The error for ordinal or binary data. `bullets` say what in the call makes
# the data ordinal, as cli templates in the caller's environment.
abort_ordinal <- function(bullets, call, .envir = parent.frame()) {
  cli_abort(
    c(
      "INLAvaan cannot fit this model of ordinal or binary data.",
      bullets,
      "i" = "This version fits factor models whose items are all binary, also with
             covariates that predict the factors. More models of ordinal data
             come in a later release.",
      "i" = "For now, fit the model with {.pkg lavaan} (for example with
             {.code estimator = \"WLSMV\"}) or {.pkg blavaan}."
    ),
    class = "inlavaan_ordinal",
    call = call,
    .envir = .envir
  )
}

# A fit that INLAvaan 0.4.0 or earlier made with ordinal or binary data, by the
# pairwise likelihood, can still be read from a file. This version has no code
# for its scaling (~*~) rows or for the coding of its ordinal columns, so the
# methods whose numbers depend on them stop here rather than return wrong
# numbers. `int` is the internal list of the fit, and `fn` names the method.
check_saved_ordinal_fit <- function(int, fn) {
  if (is_binary_fit(int)) {
    return(invisible(int))
  }
  lavmodel <- int$lavmodel
  if (
    is.null(lavmodel) ||
      (!isTRUE(lavmodel@categorical) && identical(lavmodel@estimator, "ML"))
  ) {
    return(invisible(int))
  }
  cli_abort(
    c(
      "{.fn {fn}} cannot use this fit, which holds ordinal or binary data.",
      "i" = "INLAvaan 0.4.0 and earlier fitted such data by a pairwise
             likelihood, which this version no longer has.",
      "i" = "Fit the model with {.pkg lavaan} or {.pkg blavaan}, or read the
             fit with INLAvaan 0.4.0."
    ),
    class = "inlavaan_ordinal",
    call = NULL
  )
}
