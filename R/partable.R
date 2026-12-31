partable_classify_sem_matrix <- function(
  lhs,
  op,
  rhs,
  ov.names,
  std.ov,
  std.lv
) {
  lhs_is_ov <- lhs %in% ov.names
  rhs_is_ov <- rhs %in% ov.names

  if (op == "=~") {
    return("lambda")
  }

  if (op == "<~") {
    return("wmat")
  }

  if (op == "~~") {
    if (lhs_is_ov & rhs_is_ov) {
      if (lhs == rhs) {
        return("theta_var")
      } else {
        if (isTRUE(std.ov)) {
          return("theta_cor")
        } else {
          return("theta_cov")
        }
      }
    } else {
      (!lhs_is_ov & !rhs_is_ov)
    }
    if (lhs == rhs) {
      return("psi_var")
    } else {
      if (isTRUE(std.lv)) {
        return("psi_cor")
      } else {
        return("psi_cov")
      }
    }
  }

  if (op == "~*~") {
    return("delta")
  }

  if (op == "~") {
    # if (!lhs_is_ov) {
    return("beta")
    # }
  }

  if (op == "~1") {
    if (lhs_is_ov) {
      return("nu")
    } else if (!lhs_is_ov) {
      return("alpha")
    }
  }

  if (op == "|") {
    return("tau")
  }
  if (op == ":=") {
    return("defined")
  }
  if (op %in% c("==", "<", ">")) {
    return("constraint")
  }
  if (op == "@") {
    return("fixed")
  }

  return(NA_character_) # nocov
}

partable_prior_from_row <- function(matrix, lhs, rhs, op, dp) {
  is_var <- grepl("_var", matrix)

  if (matrix == "nu") {
    return(dp[["nu"]])
  }
  if (matrix == "alpha") {
    return(dp[["alpha"]])
  }
  if (matrix == "lambda") {
    return(dp[["lambda"]])
  }
  if (matrix == "beta") {
    return(dp[["beta"]])
  }
  if (matrix == "wmat") {
    return(dp[["wmat"]])
  }

  if (grepl("theta", matrix)) {
    return(if (is_var) dp[["theta"]] else dp[["rho"]])
  }
  if (grepl("psi", matrix)) {
    return(if (is_var) dp[["psi"]] else dp[["rho"]])
  }

  if (matrix == "tau") {
    return(dp[["tau"]])
  }

  return(NA_character_)
}

safe_tanh <- function(x, eps = 1e-6) {
  (1 - eps) * tanh(x)
}

# The transform that takes a parameter to its unrestricted scale, by the matrix
# of its row: "log" for a variance, "atanh" for a correlation or a covariance,
# "asin" for the standardised loading of a binary item, and "identity" for the
# rest. It takes a vector of matrix names.
partable_transform_type <- function(matrix) {
  out <- rep("identity", length(matrix))
  out[grepl("theta_var|psi_var", matrix)] <- "log"
  out[grepl("theta_cor|theta_cov|psi_cor|psi_cov", matrix)] <- "atanh"
  out[matrix %in% "lambda_std"] <- "asin"
  out
}

# sin(x) for an angle between -pi / 2 and pi / 2, and NaN beyond
sin_inside <- function(x) {
  x[abs(x) > pi / 2] <- NaN
  sin(x)
}

partable_transform_funcs <- function(matrix) {
  type <- partable_transform_type(matrix)
  g <- identity
  g_prime <- function(x) 1
  ginv <- identity
  ginv_prime <- function(x) 1
  ginv_prime2 <- function(x) 0

  if (type == "log") {
    g <- log
    g_prime <- function(x) 1 / x
    ginv <- exp
    ginv_prime <- exp
    ginv_prime2 <- exp
  }

  if (type == "atanh") {
    g <- atanh
    g_prime <- function(x) 1 / (1 - x^2)
    ginv <- tanh
    ginv_prime <- function(x) 1 - tanh(x)^2
    ginv_prime2 <- function(x) -2 * safe_tanh(x) * (1 - safe_tanh(x)^2)
  }

  # The angle of a standardised loading. The log-posterior fails beyond the
  # angles of -1 and 1, where the sine would fold back.
  if (type == "asin") {
    g <- asin
    g_prime <- function(x) 1 / sqrt(1 - x^2)
    ginv <- sin_inside
    ginv_prime <- cos
    ginv_prime2 <- function(x) -sin(x)
  }

  return(list(
    g = g,
    g_prime = g_prime,
    ginv = ginv,
    ginv_prime = ginv_prime,
    ginv_prime2 = ginv_prime2
  ))
}

# Level of each row of a two-level parameter table as an index (1, 2), with 0
# for rows outside the levels such as := rows. lavaan keeps the level as the
# syntax writes it, a number ("level: 1") or a name ("level: within").
partable_level_index <- function(pt) {
  lvl <- pt$level
  in_level <- if (is.character(lvl)) nzchar(lvl) else lvl > 0L
  in_level <- in_level & !pt$op %in% c("==", "<", ">", ":=")
  match(lvl, unique(lvl[in_level]), nomatch = 0L)
}

# Group of each row of a parameter table as an index (1, 2, ...), with 0 for
# rows outside the groups such as := rows. A model written with `group:` blocks
# gives lavaan's table the group labels as text ("group: P"). lavaan numbers the
# blocks in the order the labels appear in its table, and block 1 is the first
# group of the data. Up to 0.7-4 that is the order of the syntax, whatever the
# labels. After it, lavaan first puts the blocks in the order of the groups, by
# their labels. A table that is numbered already, or that has no group column,
# is returned as it is.
partable_group_index <- function(pt) {
  grp <- pt$group
  if (is.null(grp) || is.numeric(grp)) {
    return(grp)
  }
  in_group <- nzchar(grp) & !pt$op %in% c("==", "<", ">", ":=")
  match(grp, unique(grp[in_group]), nomatch = 0L)
}

# The lavaan object that lavaan's function `model.type` builds from the
# arguments `lavargs`. Its parameter table numbers the groups (see
# partable_group_index()), so INLAvaan reads a model written with `group:`
# blocks as it reads the same model fitted with `group =` alone.
lavaan_build <- function(model.type, lavargs) {
  if (is.character(lavargs$model)) {
    lavargs$model <- tidy_syntax(lavargs$model)
  }
  build <- function(args) {
    withCallingHandlers(
      with_prior_modifier(
        args$model,
        do.call(
          get(model.type, envir = asNamespace("lavaan")),
          args
        )
      ),
      warning = check_repeated_terms
    )
  }
  fit <- tryCatch(build(lavargs), error = function(e) {
    if (!is.null(lavargs$panel)) {
      check_panel_step(e)
    }
    if (!is_rs_fixedx_refusal(e)) {
      stop(e)
    }
    rs_fixedx_build(build, lavargs)
  })
  fit@ParTable$group <- partable_group_index(fit@ParTable)
  # The open parser preserves NA for an unlabelled group in c(NA, "b").
  fit@ParTable$label[is.na(fit@ParTable$label)] <- ""
  fit
}

# lavaan ignores the second of two statements such as `x1 ~~ x2` and
# `x2 ~~ 0*x1`, with its fixed value or prior, and only warns
check_repeated_terms <- function(w) {
  msg <- gsub("\\s+", " ", conditionMessage(w))
  pattern <- ".*duplicated elements in model syntax have been ignored: *"
  if (grepl(pattern, msg)) {
    terms <- gsub("\"", "", sub(pattern, "", msg))
    cli_abort(
      c(
        "The model has more than one statement for the same term:
         {.code {trimws(terms)}}.",
        "i" = "Write the term once, with its modifiers. A covariance can be
               written in two orders."
      ),
      class = "inlavaan_repeated_term"
    )
  }
}

# lavaan after 0.7-3 refuses a random-slope model with fixed.x = FALSE: its own
# likelihood is conditional on the covariates, so their free moments would not
# enter it. INLAvaan adds their density itself (R/random-slope-covariates.R),
# so the model is valid here.
is_rs_fixedx_refusal <- function(e) {
  msg <- gsub("\\s+", " ", conditionMessage(e))
  grepl("rv() modifier", msg, fixed = TRUE) &&
    grepl("fixed_x = TRUE", msg, fixed = TRUE)
}

# The lavaan object of a random-slope model with fixed.x = FALSE, built past
# lavaan's refusal. lavaan checks the free covariate moments only when it builds
# the random-slope cache, and it skips that step for a cache it is given. A
# first build with fixed.x = TRUE gives a cache that gets the model through
# lavaan's set-up. The cache of the model itself is then built by lavaan's own
# code, from a copy of the parameter table where the covariate moments are
# fixed, and a last build uses it. This is the cache that lavaan 0.7-3 builds
# for the model.
rs_fixedx_build <- function(build, lavargs) {
  keys <- arg_key(names(lavargs))
  args_fixed <- lavargs[!keys %in% c("conditional.x", "fixed.x")]
  args_fixed$fixed.x <- TRUE
  fit_fixed <- build(args_fixed)
  fit <- build(c(lavargs, list(slot_cache = fit_fixed@Cache)))
  pt <- fit@ParTable
  ov_l <- fit@Data@ov.names.l[[1L]]
  ov_x <- unique(unlist(lapply(seq_along(ov_l), function(b) {
    ov_l[[b]][fit@Model@ov.x.dummy.ov.idx[[b]]]
  })))
  is_x <- pt$lhs %in% ov_x
  x_moment <- is_x & (pt$op == "~1" | (pt$op == "~~" & pt$rhs %in% ov_x))
  pt$free[x_moment] <- 0L
  # Looked up here, not bound in .onLoad() with the other internals (see
  # R/lavaan-unexported.R): only a lavaan that refuses the model reaches this
  # line.
  step10_cache <- utils::getFromNamespace("lav_step10_cache", "lavaan")
  cache <- step10_cache(
    lavdata = fit@Data,
    lavmodel = fit@Model,
    lavpartable = pt,
    lavoptions = fit@Options
  )
  build(c(lavargs, list(slot_cache = cache)))
}

# Block of each row of a two-level parameter table, with 0 for rows outside the
# levels. Block (g - 1) * nlevels + l holds level l of group g, as in lavaan, so
# with one group the block is the level index.
partable_block_index <- function(pt) {
  lvl_idx <- partable_level_index(pt)
  # nocov start
  if (is.null(pt$block)) {
    return(lvl_idx)
  }
  # nocov end
  ifelse(lvl_idx > 0L, pt$block, 0L)
}

# Level names of a two-level parameter table, in level order
partable_level_labels <- function(pt) {
  idx <- partable_level_index(pt)
  pt$level[match(seq_len(max(idx)), idx)]
}

# Classes of a parameter table where each theta_cor or psi_cor row whose two
# variances are not both fixed at 1 (in its group or level) becomes a covariance
partable_cor_to_cov <- function(pt) {
  mat <- pt$mat
  value <- if (!is.null(pt$ustart)) pt$ustart else pt$start # nocov
  value[is.na(value)] <- pt$start[is.na(value)]
  unit_var <- function(v, g) {
    i <- which(pt$lhs == v & pt$op == "~~" & pt$rhs == v & pt$group == g)
    length(i) > 0L && pt$free[i[1L]] == 0L && isTRUE(value[i[1L]] == 1)
  }
  for (j in which(mat %in% c("theta_cor", "psi_cor"))) {
    if (
      !(unit_var(pt$lhs[j], pt$group[j]) && unit_var(pt$rhs[j], pt$group[j]))
    ) {
      mat[j] <- sub("_cor$", "_cov", mat[j])
    }
  }
  mat
}

inlavaanify_partable <- function(
  pt,
  dp = priors_for(),
  lavdata,
  lavoptions
) {
  nlevels <- lavdata@nlevels
  is_multilvl <- nlevels > 1
  # In a two-level table `group` becomes the block, so that the code below and
  # downstream works on each level of each group in turn
  lav_group <- pt$group
  if (is_multilvl) {
    pt$group <- partable_block_index(pt)
  }
  ngroups <- max(pt$group)
  std_ov <- lavoptions$std.ov
  std_lv <- lavoptions$std.lv
  pt$mat <- NA

  for (g in c(0, seq_len(ngroups))) {
    # Identify stuff
    if (is_multilvl) {
      ov.names <- lavdata@ov.names[[max(1L, ceiling(g / nlevels))]]
    } else {
      ov.names <- if (g == 0) NULL else lavdata@ov.names[[g]]
    }
    pt$mat[pt$group == g] <- mapply(
      partable_classify_sem_matrix,
      lhs = pt$lhs[pt$group == g],
      op = pt$op[pt$group == g],
      rhs = pt$rhs[pt$group == g],
      MoreArgs = list(ov.names = ov.names, std.ov = std_ov, std.lv = std_lv),
      SIMPLIFY = TRUE
    )
  }
  pt$mat <- unlist(pt$mat)

  # lavaan scales a composite by its marker weight even under std.lv, so a
  # covariance with a composite stays a covariance.
  comp <- unique(pt$lhs[pt$op == "<~"])
  is_comp_cor <- pt$mat %in% "psi_cor" & (pt$lhs %in% comp | pt$rhs %in% comp)
  pt$mat[is_comp_cor] <- "psi_cov"

  # A *_cor row is handed to lavaan as tanh(theta) unscaled, which is the
  # covariance only when both variances are fixed at 1. That holds for latent
  # variances under std.lv unless the user frees one (for example in a second
  # group), and almost never for residual variances under std.ov. Any other
  # such row is a covariance, so it is scaled by its standard deviations and
  # its correlation prior acts on the correlation.
  pt$mat <- partable_cor_to_cov(pt)

  # Add priors
  # Note: Possible to add own non-standard priors, but the evaluation of
  # prior_logdens() will return an error.
  user_prior <- pt$prior
  pt$prior <- mapply(
    partable_prior_from_row,
    matrix = pt$mat,
    lhs = pt$lhs,
    rhs = pt$rhs,
    op = pt$op,
    MoreArgs = list(dp = dp),
    USE.NAMES = FALSE
  )
  pt$prior[pt$free == 0L | duplicated(pt$free)] <- NA_character_
  if (!is.null(user_prior)) {
    # The open parser preserves spaces in quoted priors. Keep their previous
    # spelling so equality checks and reports agree across parsers.
    user_prior <- gsub("[[:space:]]", "", user_prior)
    # NA is no prior, as "" is. The table of an INLAvaan fit, given back as the
    # model, has NA on its fixed rows and on the later rows of each equality.
    where_user_prior <- !is.na(user_prior) & nzchar(user_prior)
    # A level-1 random slope is a placeholder, fixed to zero. Its mean and
    # variance are parameters on level 2.
    rv <- which(where_user_prior & pt$op == "~" & nzchar(pt$rv, keepNA = TRUE))
    if (length(rv)) {
      slope <- pt$rv[rv[1L]]
      prior <- user_prior[rv[1L]]
      cli_abort(
        c(
          "A prior on a random slope cannot be specified alongside {.code rv()}.",
          "i" = "For its mean, put {.code {slope} ~ prior('{prior}')*1} at level 2."
        ),
        class = "inlavaan_rv_prior"
      )
    }
    pt$prior[where_user_prior] <- user_prior[where_user_prior]

    # Parameters held equal use the prior of their first row, so a prior written
    # on another row of the class moves there.
    shared <- unique(pt$free[pt$free > 0L & duplicated(pt$free)])
    for (f in shared) {
      rows <- which(pt$free == f)
      priors <- unique(user_prior[rows][where_user_prior[rows]])
      if (length(priors) > 1L) {
        cli_abort(c(
          "Parameters held equal have different priors.",
          "x" = "{.code {partable_row_name(pt, rows)}}: {.code {priors}}.",
          "i" = "Give a prior on one of them only."
        ))
      }
      if (length(priors) == 1L) {
        pt$prior[rows] <- NA_character_
        pt$prior[rows[1L]] <- priors
      }
    }
  }

  # Add transformations to unrestricted parameter space
  tmp <- lapply(pt$mat, partable_transform_funcs)
  pt$g <- lapply(tmp, `[[`, "g")
  pt$g_prime <- lapply(tmp, `[[`, "g_prime")
  pt$ginv <- lapply(tmp, `[[`, "ginv")
  pt$ginv_prime <- lapply(tmp, `[[`, "ginv_prime")
  pt$ginv_prime2 <- lapply(tmp, `[[`, "ginv_prime2")

  # Compute starting values in unrestricted space. A covariance is held as a
  # correlation there, so its start is lavaan's start covariance over the start
  # standard deviations.
  start <- pt$start
  grp <- if ("level" %in% names(pt)) partable_block_index(pt) else pt$group
  for (j in which(grepl("cov", pt$mat))) {
    var_start <- vapply(
      c(pt$lhs[j], pt$rhs[j]),
      function(v) {
        pt$start[pt$lhs == v & pt$op == "~~" & pt$rhs == v & grp == grp[j]][1L]
      },
      numeric(1)
    )
    rho <- start[j] / sqrt(prod(var_start))
    start[j] <- if (is.finite(rho)) max(min(rho, 0.99), -0.99) else 0 # nocov
  }
  pt$parstart <- mapply(
    function(fun, val) fun(val),
    pt$g,
    start,
    USE.NAMES = FALSE
  )

  # Names as coef() gives them: the label if any, else lhs op rhs with a group
  # (".g2") or level (".l2", or ".lbetween" for a named level) suffix after the
  # first. pt$group holds the block in a two-level model, and := rows sit in
  # group 0. A two-level model with groups takes both, as in lavaan
  # ("fb=~y2.g2.l2").
  pt$names <- paste0(pt$lhs, pt$op, pt$rhs)
  if (is_multilvl) {
    grp <- ceiling(pt$group / nlevels)
    lvl <- partable_level_index(pt)
    suffix <- paste0(
      ifelse(grp > 1, paste0(".g", grp), ""),
      ifelse(lvl > 1, paste0(".l", pt$level), "")
    )
    later <- nzchar(suffix)
  } else {
    later <- pt$group > 1
    suffix <- paste0(".g", pt$group)
  }
  pt$names[later] <- paste0(pt$names[later], suffix[later])
  where_label <- pt$label != ""
  pt$names[where_label] <- pt$label[where_label]

  is_def <- pt$op == ":="
  clash <- intersect(pt$lhs[is_def], pt$label[!is_def])
  if (length(clash) > 0) {
    cli_abort(
      "Defined parameter{?s} {.code {clash}} reuse{?s/} a parameter label."
    )
  }

  # Remove pt$group if multilevel (interacts with lav_partable_labels()). With
  # groups, lavaan's own group column goes back, so labels take both suffixes.
  if (is_multilvl) {
    pt$group <- if (lavdata@ngroups > 1L) lav_group else NULL
  }

  # FIXME: Perhaps add a 'inlavaan_partable' class to this object
  pt <- as.list(pt)
  if (any(pt$op == "<~")) {
    attr(pt, "composites") <- composite_blocks(pt)
  }
  pt
}
