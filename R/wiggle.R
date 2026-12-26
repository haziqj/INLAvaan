# Approximate equality constraints, as blavaan's `wiggle` and `wiggle.sd`. A
# wiggle set is two or more free parameters that one equality class holds
# equal. Its first row in the parameter table, the anchor, keeps its own prior.
# Each other row, a follower, becomes a free parameter of its own with the
# prior normal(anchor, wiggle.sd) in place of its own prior and of the
# equality. This is the target that blavaan 0.6-1 samples with
# target = "stan". The fitted table marks the followers with two columns:
# `wiggle_anchor` (the row of the anchor, 0 elsewhere) and `wiggle_sd` (NA
# elsewhere). Fits without wiggle, and fits saved before the columns existed,
# have neither.
#
# The steps in inlavaan(): resolve_wiggle_args() checks the arguments,
# wiggle_sets() selects the sets in the table that lavaan built (after
# pack_constraints()), wiggle_unpack() gives each follower a free index of its
# own for the rebuild by lavaan, check_wiggle_rebuild() checks that the rows
# kept their places, and wiggle_mark() writes the two columns and the prior
# strings that summary() shows. The log-prior of the tether is in
# R/log-prior-and-grad.R.

## ----- Arguments -------------------------------------------------------------

# The parameter types that an entry of `wiggle` can name, as in blavaan
wiggle_types <- c("loadings", "intercepts", "means", "regressions")

# The group.equal types of variances and covariances, which blavaan refuses
wiggle_variance_types <- c(
  "residuals",
  "residual.covariances",
  "lv.variances",
  "lv.covariances"
)

# Arguments of inlavaan() that it also reads under lavaan's other spellings,
# from `...` (see drop_other_spellings()).
inlavaan_spelled_twice <- "wiggle.sd"

# The wiggle settings of a fit. `wiggle_sd` is the value of the argument
# `wiggle.sd`, `sd_given` whether it was given, and `lavargs` the list of
# `...`, which can hold another spelling of it. lavaan reads a name without
# regard to case and with `_` for `.`, so `wiggle_sd` and `Wiggle.SD` are also
# `wiggle.sd` (see arg_key()). Returns `wig`, NULL without wiggle or else the
# entries with one standard deviation for each, and `lavargs` without the other
# spellings, which lavaan does not know.
resolve_wiggle_args <- function(
  wiggle,
  wiggle_sd,
  sd_given,
  lavargs,
  add_priors
) {
  # `wiggle.sd = NULL` gives the default of inlavaan(), as update(fit,
  # wiggle.sd = NULL) does when the call has no wiggle.sd.
  if (is.null(wiggle_sd)) {
    wiggle_sd <- 0.1
    sd_given <- FALSE
  }
  at <- which(arg_key(names(lavargs)) == arg_key("wiggle.sd"))
  # As before, a spelling given as NULL counts as not given
  given <- at[!vapply(lavargs[at], is.null, logical(1))]
  spellings <- c(if (sd_given) "wiggle.sd", names(lavargs)[given])
  if (length(spellings) > 1L) {
    cli_abort(
      c(
        "Set {.arg wiggle.sd} once.",
        "x" = "It is given as {.arg {spellings}}.",
        "i" = "These spellings are the same setting."
      ),
      class = "inlavaan_wiggle_arg"
    )
  }
  if (length(given) == 1L) {
    wiggle_sd <- lavargs[[given]]
  }
  if (length(at) > 0L) {
    lavargs <- lavargs[-at]
  }

  check_wiggle_entries(wiggle)
  check_wiggle_sd(wiggle_sd, length(wiggle))
  if (length(wiggle) == 0L) {
    return(list(wig = NULL, lavargs = lavargs))
  }
  if (!isTRUE(add_priors)) {
    cli_abort(
      c(
        "{.arg wiggle} relaxes equalities with priors, but
         {.code add_priors = FALSE} turns every prior off.",
        "i" = "Leave {.code add_priors} at its default ({.code TRUE}), or drop
               {.arg wiggle}."
      ),
      class = "inlavaan_wiggle_arg"
    )
  }
  list(
    wig = list(
      wiggle = wiggle,
      sd = rep_len(as.numeric(wiggle_sd), length(wiggle))
    ),
    lavargs = lavargs
  )
}

# `wiggle` is NULL or a character vector with no NA and no empty string
check_wiggle_entries <- function(wiggle) {
  if (is.null(wiggle)) {
    return(invisible(NULL))
  }
  if (!is.character(wiggle) || anyNA(wiggle) || !all(nzchar(wiggle))) {
    cli_abort(
      c(
        "{.arg wiggle} must be a character vector of labels or parameter
         types.",
        "i" = "For example {.code wiggle = \"intercepts\"} or
               {.code wiggle = c(\"a\", \"b\")}."
      ),
      class = "inlavaan_wiggle_arg"
    )
  }
  invisible(NULL)
}

# `wiggle.sd` is one positive finite number, or one for each entry of `wiggle`
check_wiggle_sd <- function(wiggle_sd, n_entries) {
  allowed <- unique(c(1L, max(n_entries, 1L)))
  problem <- if (!is.numeric(wiggle_sd)) {
    "It is of class {.cls {class(wiggle_sd)}}."
  } else if (!(length(wiggle_sd) %in% allowed)) {
    "It has length {length(wiggle_sd)}, and {.arg wiggle} has {n_entries}
     entr{?y/ies}."
  } else if (any(!is.finite(wiggle_sd) | wiggle_sd <= 0)) {
    "It holds {.val {wiggle_sd}}."
  }
  if (is.null(problem)) {
    return(invisible(NULL))
  }
  # update() keeps the wiggle.sd of the fit when it gets a new wiggle
  hint <- if (is.numeric(wiggle_sd) && !(length(wiggle_sd) %in% allowed)) {
    c(
      "i" = "With {.fn update}, give {.arg wiggle.sd} again with a new
             {.arg wiggle}, for example
             {.code update(fit, wiggle = NULL, wiggle.sd = 0.1)}."
    )
  }
  cli_abort(
    c(
      "{.arg wiggle.sd} must be one positive number, or one for each entry of
       {.arg wiggle}.",
      "x" = problem,
      hint
    ),
    class = "inlavaan_wiggle_arg"
  )
}

## ----- Selection -------------------------------------------------------------

# The kind of each row of a parameter table, by its operator: the names of
# wiggle_types, "thresholds", "variances" (variances and covariances),
# "composite", or NA. A `~1` row is an intercept when its variable is
# observed and a mean when it is latent, as in blavaan.
wiggle_row_kind <- function(pt) {
  kind <- rep(NA_character_, length(pt$op))
  kind[pt$op == "=~"] <- "loadings"
  kind[pt$op == "~"] <- "regressions"
  is_lv <- pt$lhs %in% lavaan::lavNames(pt, "lv")
  kind[pt$op == "~1" & !is_lv] <- "intercepts"
  kind[pt$op == "~1" & is_lv] <- "means"
  kind[pt$op == "|"] <- "thresholds"
  kind[pt$op == "~~"] <- "variances"
  kind[pt$op == "<~"] <- "composite"
  kind
}

# The wiggle sets of a parameter table, as list(rows, sd, entry) with the
# anchor in rows[1]. The table is the one lavaan built, after
# pack_constraints(), so that parameters held equal share one free index. An
# entry is a label, which takes the rows with that label, or a type, which
# takes the free labelled rows of that type and splits them by label. A label
# wins over a type of the same name, as in blavaan. An entry that selects
# nothing, or that selects what INLAvaan cannot relax, stops with an error.
wiggle_sets <- function(pt, wiggle, sd) {
  kind <- wiggle_row_kind(pt)
  labelled <- nzchar(pt$label) & !pt$op %in% c("==", "<", ">", ":=")
  free <- pt$free > 0L
  sets <- list()
  for (e in seq_along(wiggle)) {
    entry <- wiggle[e]
    if (entry %in% pt$label[labelled]) {
      rows <- which(labelled & pt$label == entry)
      abort_wiggle_kind(pt, rows, kind[rows], entry)
      rows <- rows[free[rows]]
      if (length(rows) < 2L) {
        abort_wiggle_one_label(pt, rows, entry)
      }
      check_wiggle_one_kind(pt, rows, kind[rows], entry)
      new <- list(rows)
    } else if (entry %in% wiggle_types) {
      rows <- which(labelled & free & kind %in% entry)
      by_label <- split(rows, factor(pt$label[rows], unique(pt$label[rows])))
      new <- unname(by_label[lengths(by_label) >= 2L])
      of_type <- which(kind %in% entry)
      if (length(new) == 0L && length(of_type) > 0L && !any(free[of_type])) {
        # For example the latent means under group.equal = "means", which
        # lavaan fixes at zero in every group.
        cli_abort(
          c(
            "{.val {entry}} in {.arg wiggle} selects only fixed parameters, so
             there is no equality to relax.",
            "i" = "The model fixes {.code {partable_row_name(pt, of_type)}}."
          ),
          class = "inlavaan_wiggle_empty"
        )
      }
      if (length(new) == 0L) {
        cli_abort(
          c(
            "{.val {entry}} in {.arg wiggle} selects no free parameters held
             equal.",
            "i" = "Hold them equal first, with {.code group.equal} or shared
                   labels."
          ),
          class = "inlavaan_wiggle_empty"
        )
      }
    } else if (entry %in% wiggle_variance_types) {
      abort_wiggle_kind(pt, integer(0), "variances", entry)
    } else if (entry == "thresholds") {
      abort_wiggle_kind(pt, integer(0), "thresholds", entry)
    } else if (startsWith(entry, "composite")) {
      # unreachable while inlavaan() refuses wiggle in a model with composites
      # nocov start
      abort_wiggle_kind(pt, integer(0), "composite", entry)
      # nocov end
    } else {
      abort_wiggle_unknown(pt, entry, labelled & free)
    }
    for (rows in new) {
      sets[[length(sets) + 1L]] <- list(
        rows = sort(rows),
        sd = sd[e],
        entry = entry
      )
    }
  }
  check_wiggle_overlap(pt, sets)
  check_wiggle_classes(pt, sets)
  sets
}

# Stop when the rows of an entry are of a kind that cannot be relaxed. With no
# rows, `kind` is the kind that the entry names.
abort_wiggle_kind <- function(pt, rows, kind, entry) {
  if (any(kind %in% "variances")) {
    cli_abort(
      c(
        "{.arg wiggle} cannot relax equal variances or covariances.",
        "x" = "{.val {entry}} selects {.code ~~} parameters.",
        "i" = "It works on loadings, intercepts, latent means and
               regressions."
      ),
      class = "inlavaan_wiggle_unsupported"
    )
  }
  if (any(kind %in% "thresholds")) {
    cli_abort(
      c(
        "{.arg wiggle} cannot relax equal thresholds.",
        "i" = "blavaan relaxes thresholds on the scale of the gaps between
               them, and INLAvaan puts their prior on the thresholds, so the
               same {.arg wiggle.sd} would set another prior."
      ),
      class = "inlavaan_wiggle_unsupported"
    )
  }
  # unreachable while inlavaan() refuses wiggle in a model with composites
  # nocov start
  if (any(kind %in% "composite")) {
    abort_wiggle_composites()
  }
  # nocov end
  # unreachable while ordinal data are refused: every other labelled op has a kind
  # nocov start
  if (anyNA(kind)) {
    op <- unique(pt$op[rows[is.na(kind)]])
    cli_abort(
      "{.arg wiggle} cannot relax {.code {op}} parameters.",
      class = "inlavaan_wiggle_unsupported"
    )
  }
  # nocov end
  invisible(NULL)
}

# Stop on a label of fewer than two free parameters. A constraint such as
# `a == b` can hold its one parameter equal to others, and `wiggle` does not
# relax that equality, so the error names the constraint.
abort_wiggle_one_label <- function(pt, rows, entry) {
  tied <- setdiff(which(pt$free > 0L & pt$free %in% pt$free[rows]), rows)
  if (length(tied) > 0L) {
    cli_abort(
      c(
        "{.val {entry}} in {.arg wiggle} labels one free parameter, and a
         constraint holds it equal to {.code {partable_row_name(pt, tied)}}.",
        "i" = "{.arg wiggle} relaxes the equality of a label that the
               parameters share, not that of a constraint with {.code ==}.
               Give them one label and drop the constraint."
      ),
      class = "inlavaan_wiggle_constraint"
    )
  }
  cli_abort(
    "{.val {entry}} in {.arg wiggle} labels {length(rows)} free
     parameter{?s}, so there is no equality to relax.",
    class = "inlavaan_wiggle_empty"
  )
}

# Stop on an entry that is neither a label nor a type. The hints name a type
# close to the entry, such as "intercepts" for "intercept", and the labels that
# the model itself shares. lavaan's automatic labels, such as ".p2.", mean
# nothing to the user and are left out. `labelled` marks the free labelled rows.
abort_wiggle_unknown <- function(pt, entry, labelled) {
  dist <- drop(utils::adist(entry, wiggle_types, ignore.case = TRUE))
  near <- wiggle_types[dist == min(dist) & dist <= max(1, nchar(entry) %/% 4)]
  labs <- pt$label[labelled]
  shared <- unique(labs[duplicated(labs)])
  shared <- shared[!grepl("^\\.p[0-9]+\\.$", shared)]
  cli_abort(
    c(
      "{.val {entry}} in {.arg wiggle} is not a label of the model or a
       parameter type.",
      if (length(near) > 0L) c("i" = "Did you mean {.val {near}}?"),
      "i" = "An entry is a label that two or more free parameters share, or
             one of {.val {wiggle_types}}.",
      if (length(shared) > 0L) {
        c("i" = "The model shares the labels {.val {shared}}.")
      }
    ),
    class = "inlavaan_wiggle_unknown"
  )
}

# Stop when a label holds parameters of more than one type equal, such as a
# loading and an intercept. blavaan refuses an equality across its model
# matrices, so it has no such model, and a prior that centres a parameter of
# one type on a parameter of another type has no clear scale.
check_wiggle_one_kind <- function(pt, rows, kind, entry) {
  kinds <- unique(kind)
  if (length(kinds) <= 1L) {
    return(invisible(NULL))
  }
  cli_abort(
    c(
      "{.val {entry}} in {.arg wiggle} labels parameters of more than one
       type: {kinds}.",
      "x" = "It labels {.code {partable_row_name(pt, rows)}}.",
      "i" = "Each set of approximate equalities holds parameters of one type,
             as in blavaan. Give each type a label of its own."
    ),
    class = "inlavaan_wiggle_unsupported"
  )
}

abort_wiggle_composites <- function() {
  cli_abort(
    "{.arg wiggle} cannot be used in a model with composites ({.code <~})
     yet.",
    class = "inlavaan_wiggle_unsupported"
  )
}

# No row may be in two sets. This also catches an entry given twice.
check_wiggle_overlap <- function(pt, sets) {
  rows <- unlist(lapply(sets, `[[`, "rows"))
  twice <- unique(rows[duplicated(rows)])
  if (length(twice) == 0L) {
    return(invisible(NULL))
  }
  cli_abort(
    c(
      "{.arg wiggle} selects {.code {partable_row_name(pt, twice)}} more than
       once.",
      "i" = "Each parameter can be in one entry of {.arg wiggle} only."
    ),
    class = "inlavaan_wiggle_overlap"
  )
}

# A set must be a whole equality class: its rows share one free index, and no
# other row has it. A constraint such as `a == b` that ties the set to other
# rows would otherwise be relaxed in part.
check_wiggle_classes <- function(pt, sets) {
  for (s in sets) {
    f <- unique(pt$free[s$rows])
    others <- setdiff(which(pt$free > 0L & pt$free %in% f), s$rows)
    if (length(f) == 1L && length(others) == 0L) {
      next
    }
    cli_abort(
      c(
        "{.val {s$entry}} in {.arg wiggle} selects parameters that a
         constraint also ties to {.code {partable_row_name(pt, others)}}.",
        "i" = "Relax all of them or none: drop the constraint or the entry."
      ),
      class = "inlavaan_wiggle_constraint"
    )
  }
  invisible(NULL)
}

## ----- Unpacking -------------------------------------------------------------

# The table for lavaan to rebuild the model from, with each follower a free
# parameter of its own. A follower loses the shared label, so that it is named
# by its row, and a prior() written on any row of a set goes to the anchor.
# The free indices are renumbered in order of first appearance, which is the
# order of the parameters in inlavaan().
wiggle_unpack <- function(pt, sets) {
  # nocov start
  if (length(sets) == 0L) {
    return(pt)
  }
  # nocov end
  if (!is.null(pt$prior)) {
    for (s in sets) {
      # The table of an INLAvaan fit has NA where a row has no prior
      p <- pt$prior[s$rows]
      priors <- unique(p[!is.na(p) & nzchar(p)])
      if (length(priors) > 1L) {
        cli_abort(
          c(
            "Parameters held approximately equal have different priors.",
            "x" = "{.code {partable_row_name(pt, s$rows)}}:
                   {.code {priors}}.",
            "i" = "Give a prior on one of them only. It goes to the first, and
                   the others take the normal prior of {.arg wiggle.sd}."
          ),
          class = "inlavaan_wiggle_prior"
        )
      }
      if (length(priors) == 1L) {
        pt$prior[s$rows] <- ""
        pt$prior[s$rows[1L]] <- priors
      }
    }
  }
  key <- pt$free
  nxt <- max(pt$free)
  for (s in sets) {
    fol <- s$rows[-1L]
    key[fol] <- nxt + seq_along(fol)
    nxt <- nxt + length(fol)
    pt$label[fol] <- ""
  }
  fr <- which(pt$free > 0L)
  pt$free[fr] <- match(key[fr], unique(key[fr]))
  pt
}

# The rows of the sets are row numbers, so the table that lavaan rebuilt must
# have the rows of the table it was given, in the same order.
check_wiggle_rebuild <- function(pt_new, pt_sent) {
  cols <- c("lhs", "op", "rhs", "label")
  cols <- c(cols, intersect(c("group", "level", "block"), names(pt_sent)))
  same <- vapply(
    cols,
    function(col) identical(pt_new[[col]], pt_sent[[col]]),
    logical(1)
  )
  same_free <- identical(
    as.integer(pt_new$free),
    as.integer(pt_sent$free)
  )
  if (all(same) && same_free) {
    return(invisible(NULL))
  }
  # nocov start
  cli_abort(
    "lavaan changed the parameter table of the approximate equalities.",
    .internal = TRUE
  )
  # nocov end
}

## ----- Marks -----------------------------------------------------------------

# The columns `wiggle_anchor` and `wiggle_sd` of an INLAvaan table, and the
# prior string of each follower, normal(<anchor>,<wiggle.sd>), which summary()
# shows. The log-prior reads the columns, not the string.
wiggle_mark <- function(pt, sets) {
  if (length(sets) == 0L) {
    return(pt)
  }
  n <- length(pt$free)
  pt$wiggle_anchor <- integer(n)
  pt$wiggle_sd <- rep(NA_real_, n)
  for (s in sets) {
    a <- s$rows[1L]
    fol <- s$rows[-1L]
    pt$wiggle_anchor[fol] <- a
    pt$wiggle_sd[fol] <- s$sd
    pt$prior[fol] <- paste0(
      "normal(",
      pt$names[a],
      ",",
      with_decimal_point(as.character(s$sd)),
      ")"
    )
  }
  rows <- wiggle_set_rows(pt)
  identity_mat <- pt$mat[rows] %in% c("lambda", "beta", "nu", "alpha")
  # nocov start
  if (!all(identity_mat & pt$free[rows] > 0L)) {
    cli_abort(
      "An approximate equality is on a parameter that is not free or not on
       the identity scale.",
      .internal = TRUE
    )
  }
  # nocov end
  pt
}

## ----- Marked rows -----------------------------------------------------------

# The rows of the followers of the wiggle sets
wiggle_follower_rows <- function(pt) {
  if (is.null(pt$wiggle_anchor)) {
    return(integer(0))
  }
  which(pt$wiggle_anchor > 0L)
}

# The rows of the wiggle sets: the followers and their anchors
wiggle_set_rows <- function(pt) {
  fol <- wiggle_follower_rows(pt)
  sort(unique(c(fol, pt$wiggle_anchor[fol])))
}
