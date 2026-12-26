# Finite differences. Every step `h` is per coordinate and recycled to the
# length of `x`, so callers can scale the steps by the posterior SDs once those
# are known.

# Central-difference gradient of a scalar function: 2m calls of `fn`.
fd_grad <- function(fn, x, h) {
  m <- length(x)
  h <- rep_len(h, m)
  g <- numeric(m)
  for (j in seq_len(m)) {
    xp <- xm <- x
    xp[j] <- x[j] + h[j]
    xm[j] <- x[j] - h[j]
    g[j] <- (fn(xp) - fn(xm)) / (2 * h[j])
  }
  g
}

# Central-difference Jacobian of a gradient function: 2m calls of `gr`.
fd_jacobian <- function(gr, x, h) {
  m <- length(x)
  h <- rep_len(h, m)
  H <- matrix(0, m, m)
  for (j in seq_len(m)) {
    xp <- xm <- x
    xp[j] <- x[j] + h[j]
    xm[j] <- x[j] - h[j]
    H[, j] <- (gr(xp) - gr(xm)) / (2 * h[j])
  }
  H
}

# Hessian of a scalar function from function values alone. The diagonal uses
# the usual three-point second difference. Each off-diagonal entry reuses the
# axial points and needs only two new calls,
#   f(x + hi ei + hj ej) + f(x - hi ei - hj ej) - f(x +- hi ei) - f(x +- hj ej)
#     + 2 f(x) = 2 hi hj H_ij + O(h^4),
# so the error is O(h^2), as for the four-point formula, at m^2 + m + 1 calls
# of `fn` rather than 2m^2 + 1.
fd_hessian <- function(fn, x, h, f0 = fn(x)) {
  m <- length(x)
  h <- rep_len(h, m)
  fp <- fm <- numeric(m)
  H <- matrix(0, m, m)
  for (i in seq_len(m)) {
    xp <- xm <- x
    xp[i] <- x[i] + h[i]
    xm[i] <- x[i] - h[i]
    fp[i] <- fn(xp)
    fm[i] <- fn(xm)
    H[i, i] <- (fp[i] - 2 * f0 + fm[i]) / h[i]^2
  }
  if (m > 1) {
    for (i in seq_len(m - 1)) {
      for (j in (i + 1):m) {
        xpp <- xmm <- x
        xpp[c(i, j)] <- x[c(i, j)] + h[c(i, j)]
        xmm[c(i, j)] <- x[c(i, j)] - h[c(i, j)]
        H[i, j] <- H[j, i] <- (fn(xpp) +
          fn(xmm) -
          fp[i] -
          fm[i] -
          fp[j] -
          fm[j] +
          2 * f0) /
          (2 * h[i] * h[j])
      }
    }
  }
  H
}

# Second derivative of a scalar function along direction `v` at `x`, from
# three calls (two when f(x) is supplied).
fd_curvature <- function(fn, x, v, h, f0 = fn(x)) {
  (fn(x + h * v) - 2 * f0 + fn(x - h * v)) / h^2
}

# Format a number of seconds for messages: "593ms", "2.8s", "1m 5s". The
# unit is chosen after rounding, so 0.9996 is "1.0s", not "1000ms", and 119.6
# is "2m 0s", not "1m 60s".
format_time <- function(s) {
  if (round(1000 * s) < 1000) {
    paste0(round(1000 * s), "ms")
  } else if (round(s, 1) < 60) {
    paste0(format(round(s, 1), nsmall = 1), "s")
  } else {
    s <- round(s)
    paste0(s %/% 60, "m ", s %% 60, "s")
  }
}

elapsed <- function() {
  proc.time()[["elapsed"]]
}

# The colours of the console output, one per role. The default theme is
# vanilla. The accent is the amber of a cured vanilla pod, between the bean
# and the orchid's throat of the logo (lab/logo/logo.R), and marks the rules
# and the values to read first. The muted colour is cli's "grey", the grey of
# the times of cli_progress_step(), so that the progress lines of a package
# that copies the engine match its own. Each colour is anything that
# cli::make_ansi_style() takes, and cli shows the nearest colour a console
# has, or none. The role "stage" is the style of the text of the line that
# ends a stage of a fit, bold by default, and any role can be "none".
vanilla_theme_default <- c(
  accent = "#B5772E",
  muted = "grey",
  ok = "green",
  warn = "yellow",
  fail = "red",
  stage = "bold"
)

# The theme in use: the default, with the roles that the option
# "<package>.theme" replaces, for example c(accent = "steelblue"). The option
# is named by the package that holds the engine, so each package that copies
# the engine has its own. Names that are not roles are ignored.
theme_colours <- function() {
  theme <- vanilla_theme_default
  user <- unlist(getOption(paste0(utils::packageName(), ".theme")))
  if (is.character(user) && !is.null(names(user))) {
    known <- names(user) %in% names(theme)
    theme[names(user)[known]] <- user[known]
  }
  theme
}

# The colour of a role, and text styled in it.
theme_colour <- function(role) {
  theme_colours()[[role]]
}

col_role <- function(role, x) {
  style <- theme_colour(role)
  if (style %in% c("none", "")) {
    return(x)
  }
  cli::make_ansi_style(style)(x)
}

col_accent <- function(x) col_role("accent", x)
col_muted <- function(...) col_role("muted", paste0(...))
col_ok <- function(x) col_role("ok", x)
col_warn <- function(x) col_role("warn", x)
col_fail <- function(x) col_role("fail", x)

# The width of everything the package prints: the console's, but never more
# than 80 columns. cli::console_width() follows options(width) in knitr, so a
# document can set a narrower width for its output.
out_width <- function() {
  min(cli::console_width(), 80L)
}

# Errors and warnings, formatted by cli but raised with base R. cli_abort()
# and cli_warn() go through rlang, which cli only suggests, so they could
# fail where rlang is not installed. Conditions carry the class
# "inlavanilla_error" or "inlavanilla_warning". An error raised while another
# is being handled keeps it as `parent`, and its message is appended.
abort <- function(
  message,
  class = NULL,
  parent = NULL,
  call = NULL,
  .envir = parent.frame()
) {
  old <- options(cli.condition_width = out_width())
  on.exit(options(old))
  msg <- cli::format_error(message, .envir = .envir)
  if (!is.null(parent)) {
    msg <- paste0(msg, "\nCaused by error: ", conditionMessage(parent))
  }
  stop(structure(
    class = c(class, "inlavanilla_error", "error", "condition"),
    list(message = msg, call = call, parent = parent)
  ))
}

# A warning is wrapped to out_width(), like the rest of the output. It also
# carries its message as plain text, with no colours and no line wrapping,
# for the record of warnings in a fit (see warning_text()).
warn <- function(message, class = NULL, .envir = parent.frame()) {
  force(.envir)
  old <- options(cli.condition_width = out_width())
  on.exit(options(old))
  warning(structure(
    class = c(class, "inlavanilla_warning", "warning", "condition"),
    list(
      message = cli::format_warning(message, .envir = .envir),
      call = NULL,
      text = format_plain(message, .envir)
    )
  ))
}

format_plain <- function(message, .envir) {
  old <- options(
    cli.condition_width = Inf,
    cli.width = Inf,
    cli.num_colors = 1
  )
  on.exit(options(old))
  cli::format_warning(message, .envir = .envir)
}

# The message of a warning as plain text: the package's own from warn(), any
# other with its colours stripped.
warning_text <- function(w) {
  if (inherits(w, "inlavanilla_warning") && is.character(w[["text"]])) {
    w[["text"]]
  } else {
    cli::ansi_strip(conditionMessage(w))
  }
}

# The checks that summary() flags, each TRUE when flagged: the gap between
# grad and logpost, the mode, the VB step and the check of the one step, the
# Hessian condition number, the VB shift, and, for skew-normal
# marginals, NMAD, the unscanned mass, the tails, the ridge bend and the mean
# gap. `dg` is from diagnostics_internal(). The levels are those of the
# fit-time warning (warn_levels), which raises every one of these but the ridge
# bend and the mean gap (summary_levels), and the check of the one step, which
# has a warning of its own (warn_vb_check()). A check that did not run is not
# flagged; a value that is not finite is. print() counts the flags, and
# summary() prints one "!" line for each and colours the flagged cells of its
# table, all from param_flags().
check_flags <- function(dg, gaussian) {
  pf <- param_flags(dg, gaussian)
  c(
    grad_gap = any(pf[, "grad_gap"]),
    mode = any(pf[, "mode_shift_sigma"]),
    vb_step = any(pf[, "vb_step_sigma"]),
    vb_check = vb_solved(dg),
    hess_cond = off_level(
      dg$global[["hess_cond_cor"]],
      warn_levels$hess_cond
    ),
    vb = any(pf[, "vb_shift_sigma"]),
    nmad = any(pf[, "nmad"]),
    unscanned_mass = any(pf[, "unscanned_mass"]),
    tails = any(pf[, "tails"]),
    ridge_bend = any(pf[, "ridge_bend"]),
    mean_gap = any(pf[, "mean_gap"])
  )
}

# Whether the one-step check failed and the VB equation was solved instead.
# The fit is then flagged by `vb_check`, and the step still to go where the
# solve stopped is recorded but is not a flag: the solve stops at a budget,
# and the flag of the check already says that the fit needs care.
vb_solved <- function(dg) {
  isTRUE(dg$global[["vb_solve"]] == 1)
}

# The per-parameter flags behind check_flags(): a logical matrix with a row
# per parameter and a column per check, named as in dg$param.
param_flags <- function(dg, gaussian) {
  p <- dg$param
  sn <- !gaussian
  vb <- isTRUE(dg$global[["vb_applied"]] == 1)
  cbind(
    grad_gap = check_ran(p$grad_gap) &
      off_level(p$grad_gap, warn_levels$grad_gap),
    mode_shift_sigma = off_level(p$mode_shift_sigma, warn_levels$mode_shift),
    vb_step_sigma = vb &
      !vb_solved(dg) &
      check_ran(p$vb_step_sigma) &
      off_level(p$vb_step_sigma, warn_levels$vb_step),
    vb_shift_sigma = vb &
      off_level(abs(p$vb_shift_sigma), warn_levels$vb_shift),
    nmad = sn & check_ran(p$nmad) & off_level(p$nmad, warn_levels$nmad),
    unscanned_mass = sn &
      check_ran(p$unscanned_mass) &
      off_level(p$unscanned_mass, warn_levels$unscanned_mass),
    tails = sn & check_ran(p$tails) & !p$tails %in% TRUE,
    ridge_bend = sn &
      check_ran(p$ridge_bend) &
      off_level(p$ridge_bend, summary_levels$ridge_bend) &
      !scanned_laplace(dg),
    mean_gap = sn &
      vb &
      check_ran(p$mean_gap) &
      off_level(abs(p$mean_gap), summary_levels$mean_gap)
  )
}

# The posterior-SD unit, in plain ASCII where the output cannot show UTF-8.
sd_unit <- function() {
  if (cli::is_utf8_output()) "\u03c3" else " SD"
}

# The absolute shift of a mean, in plain ASCII where the output cannot show
# UTF-8.
shift_sym <- function() {
  if (cli::is_utf8_output()) "|\u03b4|" else "|shift|"
}

fmt_num <- function(x) {
  if (!is.finite(x)) {
    return(format(x))
  }
  format(signif(x, 2), scientific = x != 0 && (abs(x) < 1e-3 || abs(x) >= 1e5))
}

# Lay out a table of cells that are already formatted, as the tables of print()
# and summary() are laid out: `cells` is a character matrix of the plain cells
# and `styled` the same cells with their styling, `heads` holds the column
# headers, which are printed bold, and `rn` the row names. Widths are worked
# out on the plain strings. With `rowid`, the rows are numbered in grey before
# their names, as a tibble numbers its rows. A table wider than out_width() is
# split into blocks of columns.
cat_cells <- function(cells, styled, heads, rn, rowid = FALSE) {
  widths <- pmax(nchar(heads), apply(nchar(cells), 2, max))
  rn <- formatC(rn, width = -max(nchar(rn)))
  rn_styled <- rn
  if (rowid) {
    ids <- formatC(seq_len(nrow(cells)), width = nchar(nrow(cells)))
    rn <- paste(ids, rn)
    rn_styled <- paste(col_muted(ids), rn_styled)
  }
  rw <- max(nchar(rn))
  pad <- function(s, w) {
    vapply(seq_along(s), function(i) formatC(s[i], width = w[i]), "")
  }
  # Right-align a styled cell by the width of its plain text
  pad_cells <- function(i, cols) {
    w <- widths[cols]
    paste0(strrep(" ", w - nchar(cells[i, cols])), styled[i, cols])
  }
  # Split the columns into blocks that fit the console width, as print() does
  # for a wide matrix
  avail <- out_width() - rw
  block <- integer(length(widths))
  b <- 1L
  used <- 0
  for (j in seq_along(widths)) {
    if (used > 0 && used + widths[j] + 2 > avail) {
      b <- b + 1L
      used <- 0
    }
    block[j] <- b
    used <- used + widths[j] + 2
  }
  for (b in unique(block)) {
    cols <- block == b
    if (b > 1) {
      cli::cat_line()
    }
    cli::cat_line(
      strrep(" ", rw),
      paste0(
        "  ",
        cli::style_bold(pad(heads[cols], widths[cols])),
        collapse = ""
      )
    )
    for (i in seq_len(nrow(cells))) {
      cli::cat_line(
        rn_styled[i],
        paste0("  ", pad_cells(i, cols), collapse = "")
      )
    }
  }
}

# Format a numeric column with each number to its own precision, as the table
# of the posterior summaries is: `decimals` (one per number) is the place of
# the last significant digit, 2 for hundredths and -1 for tens. Each number
# gets that many decimals, or none where `decimals` is negative, and the column
# is laid out by align_digits(): decimal points lined up, leading zeros grey,
# and the integer digits past the last significant one grey too, though never
# the first. A number that rounds to zero prints as zero, never "-0.000".
format_decimals <- function(x, decimals) {
  n <- length(x)
  decimals <- rep_len(decimals, n)
  neg <- lhs <- rhs <- character(n)
  n_plain <- rep(Inf, n)
  for (k in seq_len(n)) {
    if (!is.finite(x[k])) {
      lhs[k] <- format(x[k])
      next
    }
    dec <- max(decimals[k], 0)
    r <- round(x[k], dec)
    if (r < 0) {
      neg[k] <- "-"
    }
    # The decimal mark is fixed, because the cells are split at the point
    num <- formatC(abs(r), format = "f", digits = dec, decimal.mark = ".")
    parts <- strsplit(num, ".", TRUE)
    lhs[k] <- parts[[1]][1]
    rhs[k] <- if (dec > 0) paste0(".", parts[[1]][2]) else ""
    if (decimals[k] < 0) {
      n_plain[k] <- max(nchar(lhs[k]) + decimals[k], 1)
    }
  }
  align_digits(neg, lhs, rhs, n_plain)
}

# Lay out a column of numbers split into sign, integer digits and decimals
# (with their point), as pillar does: the decimal points line up, with the
# integer parts right-aligned and the decimals left-aligned. Returns the plain
# cells, padded to one width, and the same cells styled: grey for "0.00"
# before the first significant digit of a number below 1 (a zero stays
# plain), and for the integer digits past the first `n_plain` (one value, or
# one per number).
align_digits <- function(neg, lhs, rhs, n_plain) {
  n <- length(lhs)
  n_plain <- rep_len(n_plain, n)
  int <- paste0(neg, lhs)
  pad_l <- strrep(" ", max(nchar(int)) - nchar(int))
  pad_r <- strrep(" ", max(nchar(rhs)) - nchar(rhs))
  plain <- paste0(pad_l, int, rhs, pad_r)
  grey <- col_muted
  styled <- character(n)
  for (k in seq_len(n)) {
    if (lhs[k] == "0" && grepl("[1-9]", rhs[k])) {
      lead <- regmatches(rhs[k], regexpr("^\\.0*", rhs[k]))
      body <- paste0(
        neg[k],
        grey(paste0("0", lead)),
        substring(rhs[k], nchar(lead) + 1)
      )
    } else if (grepl("^[0-9]+$", lhs[k]) && nchar(lhs[k]) > n_plain[k]) {
      body <- paste0(
        neg[k],
        substring(lhs[k], 1, n_plain[k]),
        grey(substring(lhs[k], n_plain[k] + 1)),
        rhs[k]
      )
    } else {
      body <- paste0(neg[k], lhs[k], rhs[k])
    }
    styled[k] <- paste0(pad_l[k], body, pad_r[k])
  }
  list(plain = plain, styled = styled)
}

# Checks of arguments, with the package's own errors

# The parameters whose marginals are Gaussian, as indices: given as indices or
# names, or NULL for none.
check_gaussian_marginals <- function(x, parnames) {
  if (is.null(x) || length(x) == 0L) {
    return(integer())
  }
  idx <- if (is.character(x)) {
    match(x, parnames)
  } else if (is.numeric(x) && all(is.finite(x)) && all(x == round(x))) {
    as.integer(x)
  } else {
    NA_integer_
  }
  if (anyNA(idx) || any(idx < 1L | idx > length(parnames))) {
    abort(
      "{.arg gaussian_marginals} must index or name parameters in {.arg init}."
    )
  }
  sort(unique(idx))
}

check_function <- function(f, arg) {
  if (!is.function(f)) {
    abort(
      "{.arg {arg}} must be a function, not {.obj_type_friendly {f}}."
    )
  }
}

# The `cores` argument, as an integer, or NULL to follow the user's plan.
check_cores <- function(cores) {
  if (is.null(cores)) {
    return(NULL)
  }
  ok <- is.numeric(cores) &&
    length(cores) == 1L &&
    is.finite(cores) &&
    cores >= 1 &&
    cores == round(cores)
  if (!ok) {
    abort(
      "{.arg cores} must be a single positive whole number, or {.code NULL}
       to follow {.code future::plan()}."
    )
  }
  as.integer(cores)
}

check_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.")
  }
}

# The VB method: one of "onestep", "full" and "none", where TRUE is the
# default and FALSE is "none", as in INLAvaan's `vb_correction`
check_vb <- function(vb_correction) {
  if (isTRUE(vb_correction)) {
    return("onestep")
  }
  if (isFALSE(vb_correction)) {
    return("none")
  }
  check_choice(vb_correction, c("onestep", "full", "none"), "vb_correction")
}

# The marginals: "skewnorm" or "gaussian", with "skewnormal" (in any case) a
# permanent alias of "skewnorm". `arg` names the argument in the error.
check_marginals <- function(marginals, arg = "marginals") {
  if (
    is.character(marginals) &&
      length(marginals) == 1L &&
      identical(tolower(marginals), "skewnormal")
  ) {
    return("skewnorm")
  }
  check_choice(marginals, c("skewnorm", "gaussian"), arg)
}

# One of `choices` (lower case), or an unambiguous abbreviation of one in any
# case, as with match.arg(): "skew" and "Gauss" both work. The whole vector
# (the default) means the first. The package's own error otherwise.
check_choice <- function(x, choices, arg) {
  if (identical(x, choices)) {
    return(choices[[1L]])
  }
  i <- NA_integer_
  if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)) {
    i <- pmatch(tolower(x), choices)
  }
  if (is.na(i)) {
    abort("{.arg {arg}} must be one of {.or {.val {choices}}}.")
  }
  choices[[i]]
}
