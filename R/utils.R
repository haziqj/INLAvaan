cli_messages <- c(
  "Laplace-ing through p dimensions",
  "Summoning Bayesian spirits",
  "Casting statistical spells",
  "Conjuring INLA magic",
  "Channeling Laplace's wizardry",
  "Harnessing the power of priors",
  "Diving into the probability pool",
  "Navigating the seas of stochasticity"
)

# Base R has %||% from R 4.4.0 only. This copy keeps it for R 4.1.0 and later.
`%||%` <- function(x, y) if (is.null(x)) y else x

# Moore-Penrose pseudoinverse (replaces MASS::ginv, uses only base svd)
ginv_base <- function(X, tol = sqrt(.Machine$double.eps)) {
  # nocov start
  s <- svd(X)
  pos <- s$d > max(tol * s$d[1], 0)
  if (all(pos)) {
    s$v %*% (1 / s$d * t(s$u))
  } else if (!any(pos)) {
    array(0, dim(X)[2:1])
  } else {
    s$v[, pos, drop = FALSE] %*%
      ((1 / s$d[pos]) * t(s$u[, pos, drop = FALSE]))
  }
  # nocov end
}

# Exploratory (ESEM) blocks, marked by efa() in the syntax, need a rotation to
# identify their loadings. INLAvaan has none, so it would report loadings of an
# unidentified model.
check_efa_blocks <- function(pt) {
  efa <- pt$efa
  if (is.null(efa) || !any(nzchar(efa))) {
    return(invisible(NULL))
  }
  blocks <- unique(efa[nzchar(efa)])
  cli_abort(
    c(
      "INLAvaan does not support exploratory blocks ({.code efa()}) yet.",
      "x" = "The model has {cli::qty(length(blocks))} efa block{?s}
             {.val {blocks}}. Without a rotation their loadings are not
             identified.",
      "i" = "Fit a confirmatory model, or use {.fn lavaan::sem} for ESEM."
    ),
    class = "inlavaan_efa"
  )
}

# Row-wise apply that always returns an nrow(X) x k matrix. Plain t(apply())
# collapses to a 1 x nrow(X) matrix when FUN returns a scalar (k = 1).
apply_rows <- function(X, FUN, ...) {
  out <- apply(X, 1, FUN, ...)
  if (is.matrix(out)) t(out) else matrix(out, ncol = 1)
}

# Evaluates `expr` and leaves the random number stream as it found it, so that
# the code after it draws the same numbers as without it. R CMD check allows
# this one assignment to the global environment.
with_rng_kept <- function(expr) {
  seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(
    if (!is.null(seed)) {
      assign(".Random.seed", seed, envir = globalenv())
      # nocov start
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
      # nocov end
    }
  )
  expr
}

# Evaluate `expr` with a decimal point, for numbers written as text that the
# package reads back or stores. as.character() and paste() follow OutDec.
with_decimal_point <- function(expr) {
  old <- options(OutDec = ".")
  on.exit(options(old))
  force(expr)
}

#' Helper function to check if two functions are the same
#'
#' @param f,g Functions to compare.
#'
#' @returns Logical.
#' @export
#'
#' @examples
#' f1 <- function(x) { x^2 + 1 }
#' f2 <- function(x) { x^2 + 1 }
#' is_same_function(f1, f2)  # TRUE
is_same_function <- function(f, g) {
  identical(deparse(body(f)), deparse(body(g)))
}

#' Convert function to single string
#'
#' @param f Function to convert.
#' @returns A single character vector representing the function.
#' @export
#'
#' @examples
#' f <- function(x) { x^2 + 1 }
#' as_fun_string(f)
as_fun_string <- function(f) {
  gsub("\\s+", " ", paste(deparse(f), collapse = " "))
}

# Check if matrix is a bad covariance (not PD, or contains NA/NaN/Inf)
is_bad_cov <- function(mat) {
  if (any(!is.finite(mat))) {
    return(TRUE)
  }
  tryCatch(
    {
      chol(mat)
      FALSE
    },
    error = function(e) TRUE
  )
}

# The upper Cholesky factor of a covariance matrix, or NULL when it is not
# finite or not positive definite (is_bad_cov() without a second
# factorisation). The engine copy has its own chol_or_null().
cov_chol <- function(mat) {
  # nocov start
  if (any(!is.finite(mat))) {
    return(NULL)
  }
  # nocov end
  tryCatch(chol(mat), error = function(e) NULL)
}

# Nearest PD via eigenvalue clamping
make_pd <- function(X, tol = 1e-8) {
  e <- eigen(X, symmetric = TRUE)
  vals <- pmax(e$values, tol * max(e$values))
  e$vectors %*% (vals * t(e$vectors))
}

#' Extract the Internal INLAvaan Object
#'
#' Returns the `inlavaan_internal` list stored inside a fitted [INLAvaan]
#' object, optionally extracting a single named element.
#'
#' @param object An object of class [INLAvaan].
#' @param what Character. Name of the element to extract from the internal
#'   list. If missing, the entire list is returned. Common elements include
#'   `"coefficients"`, `"summary"`, `"Omega"`, `"vcov_x"`,
#'   `"theta_star"`, `"approx_data"`, `"pdf_data"`, `"partable"`,
#'   `"marginal_method"`, `"nsamp"`, `"mloglik"`, `"DIC"`, `"ppp"`, `"loo"`,
#'   `"waic"`, `"test"`, `"vb"`, `"opt"`, `"timing"`, `"visual_debug"`,
#'   `"summary_draws"`, `"cor_scans"`, `"centred"`. `"centred"` holds the
#'   names of the intercepts that the fit centres (see `centring` in
#'   [inlavaan_control()]), and is empty when it centres none.
#'
#' @returns The full `inlavaan_internal` list, or the named element when
#'   `what` is supplied.
#'
#' @section The marginals in `approx_data`:
#' `approx_data` is a matrix with a row for each skew-normal marginal of the
#' fit. Its columns `xi`, `omega` and `alpha` are the location, the scale and
#' the shape that [dsnorm()], [psnorm()] and [qsnorm()] take, so the density,
#' the distribution function and the quantiles of every parameter follow from
#' it. The other columns describe how each marginal was fitted (see
#' [diagnostics()]).
#'
#' * The first rows are those of the free parameters, with the names and in the
#'   order of [coef()]. Each is the marginal of the parameter on the internal
#'   scale of the fit, on which a variance is a log variance, for example. The
#'   function `ginv` of the same parameter in `partable` maps the internal
#'   value to the parameter. It is increasing, so a quantile of the parameter
#'   is `ginv` of the quantile of its row. For a covariance, `ginv` gives the
#'   correlation. For an intercept that the fit centres (see `centring` in
#'   [inlavaan_control()] and the element `centred`), the row is the marginal
#'   of its centred coordinate, the implied mean of its variable, so `ginv` of
#'   its quantile is not a quantile of the intercept. The same holds for a
#'   correlation or covariance of a block of the xcpc map (see `cor_map` in
#'   [inlavaan_control()]): its row is the marginal of a coordinate of the
#'   map, and the correlation depends on several coordinates of its block,
#'   so `ginv` of its quantile is not a quantile of the correlation. The
#'   exception is an exact correlation (see
#'   `cor_marginals` in [inlavaan_control()]), which is `ginv` of its own
#'   coordinate. With `cor_marginals = "scan"`, the other correlations of a
#'   block have their marginals in `cor_scans`. A row with
#'   `alpha` equal to 0 is a normal marginal.
#' * The rows after them are marginals fitted to the posterior draws, on the
#'   scale that [summary()] reports: the covariances (with
#'   `cov_as_cor = FALSE`), the correlations of the blocks of the xcpc map
#'   that are summarised from the draws
#'   (and with `cov_as_cor = TRUE` their covariances, as correlations), the
#'   centred intercepts and the parameters defined with `:=`. Such a
#'   parameter then has two rows of the same name, and the second is its
#'   own. The row of a correlation of the xcpc map is the exception to the
#'   scale: it is fitted to the inverse hyperbolic tangents of the draws, so a
#'   quantile of the correlation is `tanh()` of the quantile of its row. With `sn_fit_sample = FALSE` there
#'   are no such rows.
#' * With `marginal_method = "gaussian"` there is no table (`NULL`). The
#'   marginal of a free parameter on the internal scale is then normal, with
#'   its mean in `theta_star` and its variance on the diagonal of `Omega`.
#'   For a centred intercept, this is again the marginal of its centred
#'   coordinate, and its own draws are in `summary_draws`.
#'
#' @section The marginals in `cor_scans`:
#' With `cor_marginals = "scan"` (see [inlavaan_control()]), `cor_scans` is a
#' data frame with a row for each correlation of a block of the xcpc map that
#' has a reordered scan of its own, named as its row of `summary`. Its
#' columns `xi`, `omega` and `alpha` are the skew-normal of the coordinate of
#' that correlation in the reordered block, on which the correlation is the
#' hyperbolic tangent of the coordinate, so a quantile of the correlation is
#' `tanh()` of the [qsnorm()] quantile of its row. The columns `logC`, `nmad`, `gamma1`, `tails`, `ridge_bend` and
#' `unscanned_mass` describe the scan, as in [diagnostics()], `centre` and
#' `scale` are the VB mean and the Laplace SD of the coordinate, and `order`
#' lists the variables of the block in the order of the scan. A correlation
#' that could not be scanned, or whose scan has an `nmad` above 0.1 or an
#' `unscanned_mass` above 0.05, has no row, and its name, with the reason, is
#' in the attribute `"fallback"`: it is summarised from the draws. Without
#' `cor_marginals = "scan"`, with `marginal_method = "gaussian"`, in a fit with
#' no such correlation, and in a fit made before INLAvaan had `cor_marginals = "scan"`, `cor_scans` is `NULL`.
#'
#' @section The prior mass in `cor_log_mass`:
#' With `cor_map = "xcpc"` (see [inlavaan_control()]), `cor_log_mass` is a
#' data frame with a row for each correlation block: its variables (`block`),
#' its size `d`, its number of free correlations `m`, the method (`"exact"`,
#' `"lattice"`, a fixed set of points, or `"importance"` and `"sequential"`,
#' which simulate), the log of the mass of the product of
#' the priors of its correlations on its positive definite matrices
#' (`log_mass`), and the standard error of that log (`error`).
#' `mloglik` takes off the sum of `log_mass`. A block that keeps the tanh map
#' has the method `"none"`, and its `log_mass` is `NA`, as is one that could
#' not be estimated. `mloglik` leaves the priors of these blocks unnormalised.
#' A single correlation has a row when its prior is normal or gamma, or when a
#' constraint, a fixed covariance or a composite in the model leaves it with the
#' method `"none"`. Under
#' `cor_map = "tanh"`, without priors, in a fit with no such block, and in a
#' fit made before INLAvaan normalised these priors, `cor_log_mass` is `NULL`.
#'
#' @section The draws in `summary_draws`:
#' `summary_draws` holds the posterior draws of the rows that the fit
#' summarises from draws without a fitted skew-normal: the covariances, the
#' correlations of the blocks of the xcpc map that are summarised from the
#' draws, the centred intercepts, the
#' `:=` parameters and the composite variances and
#' intercepts when `marginal_method = "gaussian"` or `sn_fit_sample = FALSE`.
#' It is a matrix with one row per draw and one column per parameter, named as
#' the rows of `summary`. [parameterestimates()] takes their quantiles for the
#' interval at any level. The centred intercepts have a draw of their own, of
#' 20000 draws or `nsamp` when that is larger (see `centring` in
#' [inlavaan_control()]). The matrix then has as many rows as the larger draw,
#' and a column of the other draws is `NA` below its `nsamp` draws.
#'
#' @seealso [INLAvaan-class], [diagnostics()], [timing()]
#'
#' @examples
#' \donttest{
#' HS.model <- "
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' "
#' utils::data("HolzingerSwineford1939", package = "lavaan")
#' fit <- acfa(HS.model, HolzingerSwineford1939, std.lv = TRUE, nsamp = 100,
#'             test = "none", silent = TRUE)
#'
#' # Full internal object
#' int <- get_inlavaan_internal(fit)
#' names(int)
#'
#' # Extract a specific element
#' get_inlavaan_internal(fit, "coefficients")
#'
#' # The 97.5% point of the first free parameter, from its skew-normal row
#' sn <- get_inlavaan_internal(fit, "approx_data")[1, ]
#' pt <- get_inlavaan_internal(fit, "partable")
#' ginv <- pt$ginv[[which(pt$free == 1)[1]]]
#' ginv(qsnorm(0.975, sn[["xi"]], sn[["omega"]], sn[["alpha"]]))
#' }
#'
#' @export
get_inlavaan_internal <- function(object, what) {
  if (!inherits(object, "INLAvaan")) {
    cli_abort("Object must be of class {.cls INLAvaan}.")
  }
  int <- object@external$inlavaan_internal
  if (missing(what)) {
    return(int)
  }
  if (!what %in% names(int)) {
    # nocov start
    cli_abort(c(
      "Element {.val {what}} not found in the internal list.",
      "i" = "Available: {.val {names(int)}}."
    ))
  } # nocov end
  int[[what]]
}

# A fit made before INLAvaan fitted with the engine (0.3.5 and earlier) has no
# field `engine`, and its other fields do not hold what the methods now read.
# The methods that read them call this first, so that they stop with a clear
# error, of class inlavaan_old_fit, instead of failing further in. The check
# reads the field, not the version, because development builds of 0.4.0 made
# fits without the engine too. update() does not call it, so that update(fit)
# refits an old fit. `fn` names the method for the message.
check_fit_layout <- function(int, fn) {
  if (!is.null(int$engine)) {
    return(invisible(int))
  }
  made_with <- if (is.null(int$version)) {
    "an older version of INLAvaan"
  } else {
    paste("INLAvaan", int$version)
  }
  cli_abort(
    c(
      "{.fn {fn}} cannot read a fit made by {made_with}, which stored its
       results in another way.",
      "i" = "Fit the model again with this version of INLAvaan, for example
             with {.code fit <- update(fit)}."
    ),
    class = "inlavaan_old_fit",
    call = NULL
  )
}

# The post-estimation quantities `test` can name, in reporting order, and
# the aliases that stand for sets of them.
test_atoms <- c("ppp", "dic", "loo", "waic")
test_aliases <- list(
  none = character(0),
  standard = c("ppp", "dic"),
  default = c("ppp", "dic"),
  full = test_atoms
)

# Expand `test` (atoms and aliases, freely mixed) into the atoms it names,
# in canonical order and without duplicates. Unknown values are an error.
resolve_test <- function(test) {
  valid <- c(names(test_aliases), test_atoms)
  if (!is.character(test) || length(test) == 0L || anyNA(test)) {
    cli_abort(c(
      "{.arg test} must be a character vector.",
      "i" = "Valid values: {.val {valid}}."
    ))
  }
  bad <- setdiff(test, valid)
  if (length(bad) > 0L) {
    cli_abort(c(
      "Unknown value{?s} in {.arg test}: {.val {bad}}.",
      "i" = "Valid values: {.val {valid}}."
    ))
  }
  atoms <- c(
    unlist(
      test_aliases[intersect(test, names(test_aliases))],
      use.names = FALSE
    ),
    intersect(test, test_atoms)
  )
  test_atoms[test_atoms %in% atoms]
}

# The record of what `test` asked for and what the fit holds. Fits saved
# before the record existed are read off the stored objects instead.
test_record <- function(int) {
  rec <- int[["test"]]
  if (is.null(rec)) {
    computed <- test_atoms[c(
      !is.null(int[["ppp"]]),
      !is.null(int$DIC),
      !is.null(int$loo),
      !is.null(int$waic)
    )]
    rec <- list(
      requested = computed,
      computed = computed,
      skipped = character(0)
    )
  }
  rec
}

# Stop in a method that needs the DIC of a fit without one, with the reason when
# the fit recorded it
abort_no_dic <- function(int, what) {
  reason <- test_record(int)$skipped["dic"]
  if (length(reason) == 1L && !is.na(reason)) {
    cli_abort(
      c(
        paste(what, "requires the DIC, which this fit does not have."),
        "x" = cli_escape(reason)
      ),
      call = NULL
    )
  }
  cli_abort(
    paste(
      what,
      "requires DIC components. Refit with {.arg test} including {.val dic}",
      "(the default {.val standard} does)."
    ),
    call = NULL
  )
}

has_test <- function(int, what) {
  what %in% test_record(int)$computed
}

# Helper function to add timing information. Adapted by Haziq Jamil. Original
# author: Luc De Wilde (lavaan).
add_timing <- function(timing, part) {
  timenow <- proc.time()[3]
  timing[[part]] <- (timenow - timing$start_time)
  timing$start_time <- timenow

  timing
}

is_lavaan <- function(object) {
  # nocov start
  is(object, "lavaan") & attr(class(object), "package") == "lavaan"
}

is_blavaan <- function(object) {
  is(object, "blavaan") & attr(class(object), "package") == "blavaan"
} # nocov end

is_INLAvaan <- function(object) {
  is(object, "INLAvaan") &&
    identical(attr(class(object), "package"), "INLAvaan")
}

# Two-level (cluster) model check from a lavData object
is_multilevel <- function(lavdata) {
  lavdata@nlevels > 1L
}

# Sampling-weights check from a lavData object. lavaan keeps the weights of
# each group in a list, with NULL for a group that has none.
has_sampling_weights <- function(lavdata) {
  !all(vapply(lavdata@weights, is.null, logical(1)))
}

# A two-level fit with composites. The casewise scores of a two-level fit take
# the moments of each level from the six LISREL matrices (twolevel_delta()),
# and a level with a composite has moments of another form. The slot is guarded
# for a model built by an older version of lavaan and stored in a saved fit.
has_twolevel_composites <- function(lavdata, lavmodel) {
  is_multilevel(lavdata) &&
    methods::.hasSlot(lavmodel, "composites") &&
    isTRUE(lavmodel@composites)
}

# Random-slope check from a lavModel object. lavaan records the `rv()`
# modifiers in two slots, one for slopes on an observed within-level
# covariate and one for slopes on a latent covariate. The slots only exist
# from lavaan 0.7-2, so guard the access for models built by an older
# version and stored in a saved fit.
has_random_slopes <- function(lavmodel) {
  if (!methods::.hasSlot(lavmodel, "rv.ov")) {
    return(FALSE) # nocov
  }
  length(lavmodel@rv.ov) > 0L || length(lavmodel@rv.lv) > 0L
}

dmode <- function(x, na.rm = TRUE) {
  if (na.rm) {
    x <- x[!is.na(x)]
  }
  if (length(x) == 0) {
    return(NA)
  }
  if (length(x) == 1) {
    return(x)
  }
  if (stats::sd(x) < .Machine$double.eps^0.5) {
    return(mean(x))
  }
  d <- stats::density(x)
  d$x[which.max(d$y)]
}

# Mode of a unimodal density f on an interval. The tolerance is relative to the
# interval width, since the default absolute tolerance of optimize() (about
# 1e-4) is too coarse for a parameter on a small scale.
density_mode <- function(f, interval, rel_tol = 1e-8) {
  stats::optimize(
    f,
    interval = interval,
    maximum = TRUE,
    tol = rel_tol * diff(range(interval))
  )$maximum
}

# Run items `ids` on a future worker. With `data$tick`, each finished item is
# signalled for the parent's progress line. The signal has a class of its own,
# because a fit would take one of the engine's for one of its own scans.
par_item_job <- function(ids, data) {
  lapply(ids, function(j) {
    val <- data$fun(j)
    if (data$tick) {
      signalCondition(structure(
        class = c("inlavaan_loo_tick", "immediateCondition", "condition"),
        list(message = "", call = NULL, item = j)
      ))
    }
    val
  })
}

# ---------------------------------------------------------------------------
# Parallel or serial lapply with cli progress.
# Follows future::plan() when `cores` is NULL (serial if no plan is set or
# future is not loaded). A numeric `cores` acts as a local override: `1`
# forces serial, and `cores > 1` sets a temporary multicore/multisession plan
# via the engine's future helpers (restored on exit) when future and
# parallelly are installed. Any worker failure falls back to evaluating the
# missing items serially in the parent.
# ---------------------------------------------------------------------------
run_parallel_or_serial <- function(
  m,
  FUN,
  cores = NULL,
  verbose = FALSE,
  msg_serial = NULL,
  msg_parallel = NULL,
  msg_done = NULL
) {
  cores <- resolve_loo_cores(cores)
  setup <- NULL
  restore <- function() NULL
  workers <- 1L
  if (!identical(cores, 1L) && m >= 2L) {
    if (is.null(cores)) {
      n_w <- par_workers()
      if (n_w >= 2L && par_has_future()) {
        workers <- n_w
      }
    } else if (cores > 1L) {
      if (!par_has_future()) {
        inform_msg(c(
          "i" = "The LOO and the WAIC will run serially, because {.arg cores}
                 needs the {.pkg future} package:
                 {.code install.packages(\"future\")}."
        ))
      } else {
        local_restore <- tryCatch(
          par_local_plan(cores),
          error = function(e) NULL
        )
        if (is.null(local_restore)) {
          inform_msg(c(
            "i" = "The LOO and the WAIC will run serially: the workers could
                   not be started."
          ))
        } else {
          restore <- local_restore
          on.exit(restore(), add = TRUE)
          workers <- par_workers()
        }
      }
    }
  }
  if (workers >= 2L) {
    setup <- tryCatch(par_globals(list(FUN)), error = function(e) NULL)
    if (is.null(setup)) {
      inform_msg(c(
        "i" = "The LOO and the WAIC will run serially: the parallel workers
               could not be set up."
      ))
    }
  }

  results <- vector("list", m)
  if (!is.null(setup)) {
    jobs <- min(workers, m)
    cores <- jobs
    step_env <- environment()
    if (verbose) {
      msg <- if (!is.null(msg_parallel)) {
        msg_parallel
      } else {
        "Processing {m} items ({cores} workers)."
      }
      done <- 0L
      step_start <- elapsed()
      cli_progress_step(msg, spinner = TRUE)
    }
    # The signals of another LOO can arrive here, with its own item numbers: a
    # call that was interrupted, or one that runs in another fork.
    ticked <- logical(m)
    tick_once <- function(j) {
      if (j <= m && !ticked[[j]]) {
        ticked[[j]] <<- TRUE
        if (verbose) {
          done <<- done + 1L
          cli_progress_update(.envir = step_env)
        }
      }
    }
    groups <- par_groups(m, jobs)
    # par_run() itself listens for the signals of a fit, which are not ours
    done_jobs <- withCallingHandlers(
      par_run(
        groups,
        par_item_job,
        list(fun = FUN, tick = verbose),
        setup,
        on_item = function(j) NULL
      ),
      inlavaan_loo_tick = function(cond) tick_once(cond$item)
    )
    filled <- logical(m)
    for (k in seq_along(groups)) {
      if (!is.null(done_jobs[[k]])) {
        results[groups[[k]]] <- done_jobs[[k]]
        filled[groups[[k]]] <- TRUE
      }
    }
    for (j in seq_len(m)) {
      if (!filled[[j]]) {
        results[[j]] <- FUN(j)
      }
      tick_once(j)
    }
  } else {
    if (verbose) {
      j <- 0L
      msg <- if (!is.null(msg_serial)) {
        msg_serial
      } else {
        "Processing {j}/{m} item{?s}."
      }
      step_start <- elapsed()
      cli_progress_step(msg, spinner = TRUE)
    }
    for (j in seq_len(m)) {
      results[[j]] <- FUN(j)
      if (verbose) cli_progress_update()
    }
  }
  # The step ends with the engine's line, as every progress line does
  if (verbose) {
    progress_step_done(if (is.null(msg_done)) msg else msg_done, step_start)
  }
  results
}

# Since its commit e1e0b92 (development version 0.7-3.3418), lavaan correlates
# a random slope with the other random effects of the between level by default
# (option auto.cov.rv). INLAvaan keeps the model of earlier versions, which its
# tests and the model zoo cover, unless the call sets the option in either
# spelling. An older lavaan does not know the option and gets nothing.
hold_auto_cov_rv <- function(lavargs) {
  set <- any(c("auto.cov.rv", "auto_cov_rv") %in% names(lavargs))
  # nocov start
  if (!set && "auto.cov.rv" %in% names(lavaan::lavOptions())) {
    lavargs$auto.cov.rv <- FALSE
  }
  # nocov end
  lavargs
}
