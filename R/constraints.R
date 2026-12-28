# INLAvaan holds parameters equal only by giving them one free index (lavaan's
# ceq.simple packing). lavaan turns that packing off for the whole table once
# the model has an explicit constraint, so shared labels and group.equal then
# also arrive as `.pN. == .pM.` rows. pack_constraints() rewrites what it can
# honour: `a == b` becomes a shared free index and `a == 0.5` (or `a` equal to a
# fixed parameter) a fixed value. Bounds that the parameterisation already
# guarantees (a variance above zero) are dropped, and anything else is refused.
# check_bounds() does the same for bounds given with lower() and upper().
# It returns NULL when the table has no constraint rows, else a parameter table
# for lavaan to rebuild the model from.
pack_constraints <- function(pt, effect_coding = "") {
  if (any(nzchar(effect_coding))) {
    cli_abort(c(
      "{.arg effect.coding} is not supported.",
      "i" = "Use marker-variable scaling (the default) or {.code std.lv = TRUE}."
    ))
  }

  con_idx <- which(pt$op %in% c("==", "<", ">"))
  if (length(con_idx) == 0L) {
    return(NULL)
  }

  # Each `==` either joins two free parameters or fixes one at a value
  bad <- character()
  pairs <- matrix(integer(), 0L, 2L)
  fixes <- list()
  for (i in con_idx) {
    txt <- paste(pt$lhs[i], pt$op[i], pt$rhs[i])
    lhs <- constraint_side(pt, pt$lhs[i])
    rhs <- constraint_side(pt, pt$rhs[i])
    types <- c(lhs$type, rhs$type)
    if (pt$op[i] != "==") {
      if (!implied_bound(pt, pt$op[i], lhs, rhs)) {
        bad[txt] <- "inequality constraints are not supported"
      }
      next
    }
    if (all(types == "free")) {
      pairs <- rbind(pairs, c(pt$free[lhs$row], pt$free[rhs$row]))
    } else if (setequal(types, c("free", "value"))) {
      # unreachable while lavaan turns a free = value constraint into a fixed parameter
      # nocov start
      side <- if (lhs$type == "free") lhs else rhs
      value <- if (lhs$type == "value") lhs$value else rhs$value
      fixes[[length(fixes) + 1L]] <- list(
        free = pt$free[side$row],
        value = value,
        txt = txt
      )
      # nocov end
    } else if (all(types == "value")) {
      if (!isTRUE(all.equal(lhs$value, rhs$value))) {
        bad[txt] <- "both sides are fixed, at different values"
      }
    } else if ("defined" %in% types) {
      bad[txt] <- "constraints on defined parameters are not supported"
    } else {
      bad[txt] <- "each side must be a single parameter or a number"
    }
  }

  # Join the free indices of each pair, then fix whole classes at a value
  root <- seq_len(max(pt$free))
  find <- function(f) {
    while (root[f] != f) {
      f <- root[f]
    }
    f
  }
  for (k in seq_len(nrow(pairs))) {
    a <- find(pairs[k, 1L])
    b <- find(pairs[k, 2L])
    root[max(a, b)] <- min(a, b)
  }
  root <- vapply(seq_along(root), find, integer(1))
  fixed_at <- rep(NA_real_, length(root))
  fixed_by <- character(length(root))
  for (fx in fixes) {
    r <- root[fx$free]
    if (!is.na(fixed_at[r]) && !isTRUE(all.equal(fixed_at[r], fx$value))) {
      bad[paste0(fixed_by[r], "\t", fx$txt)] <- paste(
        "a parameter cannot be fixed at both",
        fixed_at[r],
        "and",
        fx$value
      )
    }
    fixed_at[r] <- fx$value
    fixed_by[r] <- fx$txt
  }

  abort_constraints(bad)
  idx <- which(pt$free > 0L)
  cls <- root[pt$free[idx]]
  to_fix <- !is.na(fixed_at[cls])
  value <- fixed_at[cls[to_fix]]
  pt$ustart[idx[to_fix]] <- value
  pt$start[idx[to_fix]] <- value
  pt$est[idx[to_fix]] <- value
  pt$free[idx[to_fix]] <- 0L
  pt$free[idx[!to_fix]] <- match(cls[!to_fix], sort(unique(cls[!to_fix])))

  # lavaan allows only free parameters in a := definition, so a parameter fixed
  # here enters the definitions as its value.
  def_rows <- which(pt$op == ":=")
  for (k in which(to_fix)) {
    r <- idx[k]
    for (nm in setdiff(c(pt$label[r], pt$plabel[r]), "")) {
      pattern <- paste0(
        "(?<![[:alnum:]._])",
        gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", nm),
        "(?![[:alnum:]._])"
      )
      pt$rhs[def_rows] <- gsub(
        pattern,
        paste0("(", deparse(fixed_at[cls[k]]), ")"),
        pt$rhs[def_rows],
        perl = TRUE
      )
    }
  }

  # lavaan keeps shared free indices only in a table without constraint rows
  pt <- lapply(pt, `[`, -con_idx)
  pt$id <- seq_along(pt$id)
  pt
}

# Whether a fixed covariance in a model rebuilt from a table implies a start
# correlation beyond one. lavaan chose the start variances while the covariance
# was still free, before pack_constraints() fixed it. The log-likelihood may exist
# at such a start, but the search can then end in a wrong mode. The bound is the
# one lavaan uses for its own start values (lav_start_check_cov()).
fixed_cov_exceeds_start <- function(pt) {
  is_cov <- pt$op == "~~" & pt$lhs != pt$rhs & pt$free == 0L & pt$exo == 0L
  is_var <- pt$op == "~~" & pt$lhs == pt$rhs
  var_start <- function(v, j) {
    pt$start[is_var & pt$lhs == v & pt$block == pt$block[j]][1L]
  }
  exceeds <- vapply(
    which(is_cov),
    function(j) {
      bound <- var_start(pt$lhs[j], j) * var_start(pt$rhs[j], j)
      isTRUE(pt$start[j]^2 > bound)
    },
    logical(1)
  )
  any(exceeds)
}

# What one side of a constraint refers to: a free parameter (its row), a value
# (a number, or a fixed parameter), a defined parameter, or anything else.
constraint_side <- function(pt, s) {
  s <- trimws(s)
  num <- suppressWarnings(as.numeric(s))
  if (!is.na(num)) {
    return(list(type = "value", value = num))
  }
  is_par <- !pt$op %in% c(":=", "==", "<", ">")
  rows <- which(is_par & (pt$label == s | pt$plabel == s))
  if (length(rows) > 0L) {
    r <- rows[1L]
    if (pt$free[r] > 0L) {
      return(list(type = "free", row = r))
    }
    value <- if (is.na(pt$ustart[r])) pt$start[r] else pt$ustart[r] # nocov
    return(list(type = "value", value = value))
  }
  if (s %in% pt$lhs[pt$op == ":="]) {
    return(list(type = "defined"))
  }
  list(type = "other")
}

# Stop when `bad`, the reasons against each refused constraint or bound named by
# its text, has any entry. A clash between two constraints is keyed by both,
# separated by a tab. `hint` is a last line for the message. `binary` gives the
# advice for a model of binary items, which takes no equality constraints.
abort_constraints <- function(bad, hint = NULL, binary = FALSE) {
  if (length(bad) == 0L) {
    return(invisible())
  }
  txt <- vapply(
    strsplit(names(bad), "\t", fixed = TRUE),
    function(x) paste0("{.code ", cli_escape(x), "}", collapse = " and "),
    character(1)
  )
  bullets <- paste0(txt, ": ", bad)
  names(bullets) <- rep("x", length(bullets))
  n_con <- length(unlist(strsplit(names(bad), "\t", fixed = TRUE)))
  advice <- if (binary) {
    "For binary items, leave out the bound, or fix the parameter at a value in
     the model syntax, such as {.code 0.3*f2}. A fixed value may need
     {.code std.lv = TRUE} and the delta parameterisation."
  } else {
    "Supported: {.code a == b} and {.code a == <number>}, where {.code a} and
     {.code b} are model parameters."
  }
  cli_abort(c(
    "INLAvaan cannot honour {cli::qty(n_con)}{?this/these} constraint{?s}.",
    bullets,
    "i" = advice,
    hint
  ))
}

# Whether `lhs op rhs` only says what the parameterisation already guarantees,
# such as a variance above zero (see parameter_range()).
implied_bound <- function(pt, op, lhs, rhs) {
  if (lhs$type == "free" && rhs$type == "value") {
    row <- lhs$row
    value <- rhs$value
    is_lower <- op == ">"
  } else if (lhs$type == "value" && rhs$type == "free") {
    row <- rhs$row
    value <- lhs$value
    is_lower <- op == "<"
  } else {
    return(FALSE)
  }
  range <- parameter_range(pt, row)
  if (is_lower) value <= range[1L] else value >= range[2L]
}

# The open interval that the parameterisation keeps the free parameter of a row
# in. A variance is above zero. A covariance is a correlation times the two SDs,
# so it has limits when both variances are fixed. `unit_loadings` says that the
# loadings on a factor of variance 1 are correlations, as for binary items.
parameter_range <- function(pt, row, unit_loadings = FALSE) {
  # Rows with a shared free index take the value of the first one
  r <- match(pt$free[row], pt$free)
  is_loading <- unit_loadings && pt$op[r] == "=~"
  if (pt$op[r] != "~~" && !is_loading) {
    return(c(-Inf, Inf))
  }
  if (pt$op[r] == "~~" && pt$lhs[r] == pt$rhs[r]) {
    return(c(0, Inf))
  }
  block <- paste(pt$group, pt$level)
  ends <- if (is_loading) pt$lhs[r] else c(pt$lhs[r], pt$rhs[r])
  v <- which(
    pt$op == "~~" & pt$lhs == pt$rhs & pt$lhs %in% ends & block == block[r]
  )
  # The variance row of a composite does not hold its variance
  if (
    length(v) != length(ends) ||
      any(pt$free[v] > 0L) ||
      any(ends %in% pt$lhs[pt$op == "<~"])
  ) {
    return(c(-Inf, Inf))
  }
  limit <- sqrt(prod(pt$ustart[v]))
  if (is.na(limit) || (is_loading && limit != 1)) {
    return(c(-Inf, Inf))
  }
  c(-limit, limit)
}

# Refuse a bound that lower() or upper() puts on a parameter, as
# pack_constraints() refuses `a < 0.1`, unless it always holds. lavaan keeps
# these bounds in the columns `lower` and `upper` of the parameter table, where
# it also writes the automatic bounds of `bounds =` and `optim.bounds =`. Those
# only guide lavaan's own optimiser, so they are left out. `fit0` is the model
# that lavaan built from `lavargs`. `binary` says that the items are binary, for
# the advice in the error.
check_bounds <- function(
  fit0,
  model.type,
  lavargs,
  unit_loadings = FALSE,
  binary = FALSE
) {
  rebuild <- function(args) {
    keys <- arg_key(lavaan_arg_names(names(lavargs)))
    drop <- c("bounds", "optim.bounds", arg_key(names(args)))
    suppressMessages(suppressWarnings(
      lavaan_build(model.type, c(lavargs[!keys %in% drop], args))@ParTable
    ))
  }
  model <- lavargs$model
  is_table <- !is.character(model) && is.null(attr(model, "modifiers"))
  pt <- fit0@ParTable
  bad <- binding_bounds(pt, unit_loadings)
  if (nrow(bad) > 0L) {
    # The model without automatic bounds has only those of the user
    pt <- rebuild(list(bounds = "none"))
    bad <- binding_bounds(pt, unit_loadings)
  }
  if (is_table && nrow(bad) > 0L) {
    bad <- drop_automatic_bounds(bad, pt, model, rebuild)
  }
  # A bound on parameters held equal comes once
  bad <- bad[!duplicated(data.frame(pt$free[bad$row], bad$op)), ]
  reasons <- rep("inequality constraints are not supported", nrow(bad))
  names(reasons) <- bound_text(pt, bad)
  if (!is_table) {
    reasons <- c(reasons, broken_fixed_bounds(model, rebuild))
  }
  hint <- if (is_table) {
    c(
      "i" = "The columns {.field lower} and {.field upper} of the parameter
             table hold the bounds. Remove both columns to fit the model
             without bounds."
    )
  }
  abort_constraints(reasons, hint, binary)
}

# The finite bounds of a parameter table on free parameters that do not hold by
# themselves, one row for each bound: the row of the table, `<` or `>`, and the
# value.
binding_bounds <- function(pt, unit_loadings = FALSE) {
  one_side <- function(bound, op) {
    bound <- bound %||% rep(NA_real_, length(pt$free))
    rows <- which(pt$free > 0L & is.finite(bound))
    binds <- vapply(
      rows,
      function(r) {
        range <- parameter_range(pt, r, unit_loadings)
        if (op == ">") bound[r] > range[1L] else bound[r] < range[2L]
      },
      logical(1)
    )
    rows <- rows[binds]
    data.frame(row = rows, op = rep(op, length(rows)), value = bound[rows])
  }
  rbind(one_side(pt$lower, ">"), one_side(pt$upper, "<"))
}

# Bounds from binding_bounds() as text for messages
bound_text <- function(pt, bad) {
  if (nrow(bad) == 0L) {
    return(character())
  }
  value <- vapply(bad$value, format, character(1))
  paste(partable_row_name(pt, bad$row), bad$op, value)
}

# The bounds in the syntax that the fixed value of a parameter breaks, as
# reasons for abort_constraints(). lavaan replaces the bounds of a fixed
# parameter by its value, so the model is built again with the bounds moved to
# the `prior` modifier, which lavaan copies to the parameter table unchanged.
broken_fixed_bounds <- function(model, rebuild) {
  if (is.character(model)) {
    model <- paste(model, collapse = "\n")
    if (!grepl("(lower|upper)[[:space:]]*\\(", model)) {
      return(character())
    }
    # The parser stops at an index that only the panel data can resolve.
    model <- tryCatch(
      suppressWarnings(parse_model(model, as_data_frame = FALSE)),
      error = function(e) NULL
    )
  }
  mods <- attr(model, "modifiers")
  bounded <- vapply(
    mods,
    function(m) !is.null(m$lower) || !is.null(m$upper),
    logical(1)
  )
  if (!any(bounded)) {
    return(character())
  }
  mods <- lapply(mods, function(m) {
    m$prior <- if (!is.null(m$lower) || !is.null(m$upper)) {
      with_decimal_point(paste(m$lower %||% -Inf, m$upper %||% Inf))
    }
    m$lower <- m$upper <- NULL
    m
  })
  model$lower <- model$upper <- NULL
  attr(model, "modifiers") <- mods
  pt <- rebuild(list(model = model, bounds = "none"))

  rows <- which(pt$free == 0L & nzchar(pt$prior) & !is.na(pt$ustart))
  bounds <- strsplit(pt$prior[rows], " ", fixed = TRUE)
  broken <- function(k, op) {
    value <- as.numeric(vapply(bounds, `[`, character(1), k))
    fixed <- pt$ustart[rows]
    i <- which(if (op == ">") fixed < value else fixed > value)
    data.frame(row = rows[i], op = rep(op, length(i)), value = value[i])
  }
  bad <- rbind(broken(1L, ">"), broken(2L, "<"))
  reasons <- sprintf(
    "inequality constraints are not supported, and the parameter is fixed at %s",
    vapply(pt$ustart[bad$row], format, character(1))
  )
  names(reasons) <- bound_text(pt, bad)
  reasons
}

## ----- Automatic bounds in a parameter table ---------------------------------

# The bounds `bad` of a parameter table or lavaan fit given as the model, less
# the automatic bounds that lavaan wrote there. A fit says how it got its
# bounds. A table does not, so the automatic bounds are computed again from the
# data of the call. Bounds that only look automatic, because the table comes
# from other data or options, give a warning instead of an error.
drop_automatic_bounds <- function(bad, pt, model, rebuild) {
  drop_equal <- function(bad, auto) {
    # A two-level model gets no automatic bounds
    none <- rep(NA_real_, length(pt$free))
    lower <- auto$lower %||% none
    upper <- auto$upper %||% none
    value <- ifelse(bad$op == ">", lower[bad$row], upper[bad$row])
    same <- abs(value - bad$value) < 1e-8 * pmax(1, abs(bad$value))
    bad[!same %in% TRUE, ]
  }
  if (inherits(model, "lavaan")) {
    auto <- fit_automatic_bounds(model)
    if (length(auto$free) == length(pt$free)) {
      return(drop_equal(bad, auto))
    }
  }

  plain <- pt
  plain$lower <- plain$upper <- NULL
  for (b in c("standard", "wide", "wide.zerovar")) {
    for (std_lv in c(FALSE, TRUE)) {
      if (nrow(bad) > 0L) {
        auto <- rebuild(list(model = plain, bounds = b, std.lv = std_lv))
        bad <- drop_equal(bad, auto)
      }
    }
  }
  unclear <- looks_automatic(pt, bad)
  # With an error to come for the other bounds, the warning is not needed
  if (any(unclear) && all(unclear)) {
    # `txt` is inserted as a value, so cli does not read its braces
    txt <- bound_text(pt, bad)
    cli_warn(
      c(
        "INLAvaan ignores {length(txt)} bound{?s} in the parameter table.",
        "x" = "Ignored: {.code {txt}}.",
        "i" = "{cli::qty(length(txt))}{?It looks/They look} like the automatic
               bounds that lavaan's {.arg bounds} argument writes in the columns
               {.field lower} and {.field upper}. Remove both columns to fit
               without this warning."
      ),
      class = "inlavaan_table_bounds_ignored"
    )
  }
  bad[!unclear, ]
}

# The parameter table of a lavaan fit with only the automatic bounds that lavaan
# gave it, from the data and options of that fit. NULL when lavaan cannot build
# the model again.
fit_automatic_bounds <- function(fit) {
  pt <- fit@ParTable
  pt$lower <- pt$upper <- NULL
  opts <- fit@Options
  if (identical(opts$bounds, "none")) {
    return(pt)
  }
  opts$do.fit <- FALSE
  opts$se <- opts$test <- "none"
  opts$baseline <- FALSE
  tryCatch(
    suppressMessages(suppressWarnings(
      lavaan::lavaan(
        model = pt,
        slotOptions = opts,
        slotSampleStats = fit@SampleStats,
        slotData = fit@Data,
        sloth1 = fit@h1
      )@ParTable
    )),
    error = function(e) NULL
  )
}

# Which of the bounds `bad` of a parameter table may be automatic. lavaan bounds
# all parameters of a kind at once, and a loading or covariance on both sides
# alike. It also gives a fixed parameter its value as both bounds, which stay
# when the user frees the parameter in the table.
looks_automatic <- function(pt, bad) {
  none <- rep(NA_real_, length(pt$free))
  lower <- pt$lower %||% none
  upper <- pt$upper %||% none
  latent <- pt$lhs[pt$op %in% c("=~", "<~")]
  is_var <- pt$op == "~~" & pt$lhs == pt$rhs
  kind <- rep(NA_character_, length(pt$free))
  # A two-level model gets no automatic bounds
  if (length(unique(pt$level)) <= 1L) {
    kind[is_var] <- ifelse(pt$lhs[is_var] %in% latent, "lv.var", "ov.var")
    kind[pt$op == "~~" & !is_var] <- "covariances"
    kind[pt$op == "=~" & !pt$rhs %in% latent] <- "loadings"
  }

  is_free <- pt$free > 0L
  whole_kind <- function(bound) {
    finite <- split(is.finite(bound[is_free]), kind[is_free])
    any(vapply(finite, function(x) length(x) > 1L && all(x), logical(1)))
  }
  automatic <- !is.na(kind) & (whole_kind(lower) || whole_kind(upper))

  # One side changed by hand breaks the symmetry. A fit with its own
  # `optim.bounds` can have one other ratio of the sides in several rows.
  two_sided <- which(!is_var & is.finite(lower) & is.finite(upper))
  ratio <- -lower / upper
  for (r in two_sided) {
    alike <- abs(ratio[two_sided] - ratio[r]) < 1e-8 &
      kind[two_sided] %in% kind[r]
    symmetric <- abs(ratio[r] - 1) < 1e-8
    automatic[r] <- automatic[r] &&
      (isTRUE(symmetric) || sum(alike, na.rm = TRUE) > 1L)
  }
  pinned <- is.finite(lower) & is.finite(upper) & lower == upper
  (automatic | pinned)[bad$row]
}

## ----- Equal parameters ------------------------------------------------------

# Rows that share a free index share one internal coordinate, which pars_to_x()
# maps with the first row's transformation. That is exact only when every row
# has the same kind of transformation.
check_packed_kinds <- function(pt) {
  kind <- rep(NA_character_, length(pt$mat))
  kind[pt$mat %in% c("lambda", "beta", "wmat", "nu", "alpha", "tau")] <-
    "identity"
  kind[pt$mat %in% c("theta_var", "psi_var")] <- "variance"
  kind[pt$mat %in% c("theta_cor", "psi_cor")] <- "correlation"
  kind[pt$mat %in% c("theta_cov", "psi_cov")] <- "covariance"
  shared <- unique(pt$free[pt$free > 0L & duplicated(pt$free)])
  bad <- character()
  for (f in shared) {
    rows <- which(pt$free == f)
    if (anyNA(kind[rows]) || length(unique(kind[rows])) > 1L) {
      bad <- c(bad, paste(partable_row_name(pt, rows), collapse = " = "))
    }
  }
  if (length(bad) > 0L) {
    bullets <- paste0("{.code ", cli_escape(bad), "}")
    names(bullets) <- rep("x", length(bullets))
    cli_abort(c(
      "INLAvaan cannot hold these parameters equal.",
      bullets,
      "i" = "Equal parameters must all be loadings, regressions, composite
             weights, intercepts or thresholds (in any mix), or else all
             variances, all correlations or all covariances."
    ))
  }
  invisible(pt)
}

# Rows of a parameter table as text for messages (lhs op rhs), with the group or
# level when there is more than one.
partable_row_name <- function(pt, rows) {
  nm <- paste0(pt$lhs[rows], pt$op[rows], pt$rhs[rows])
  if (is.null(pt$level)) {
    block <- label <- pt$group
    unit <- "group"
  } else {
    block <- partable_level_index(pt)
    label <- pt$level
    unit <- "level"
  }
  if (max(block) > 1L) {
    nm <- paste0(nm, " (", unit, " ", label[rows], ")")
  }
  nm
}
