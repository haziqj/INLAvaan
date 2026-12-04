# The printer of the estimates table of summary(). It prints the table of
# pe_table() with its display columns (character columns already formatted, such
# as SD and 2.5%) in lavaan's sections: one block of sections per group and
# level, then the defined parameters and the constraints.
#
# Adapted from print.lavaan.parameterEstimates(), lav_print_format_names() and
# lav_print_format_con() of lavaan 0.7-3 (GPL (>= 2)), by Yves Rosseel and the
# lavaan authors. Every column is 8 characters wide whatever `nd` is, and the
# header, the standard errors, z, p-values and FMI of lavaan's printer are left
# out.

## ----- Names and labels ------------------------------------------------------

# The names of the rows of a section, abbreviated to 14 characters with the
# label (abbreviated to 4) in brackets after the name, and an optional prefix
# (such as "  ." for a residual).
format_pe_names <- function(row_names, labels, prefix = NULL) {
  m_w <- 14
  if (is.null(prefix)) {
    prefix <- rep("", length(row_names))
  }
  multi_b <- FALSE
  if (any(nchar(row_names) != nchar(row_names, "bytes"))) {
    multi_b <- TRUE
  }
  if (any(nchar(labels) != nchar(labels, "bytes"))) {
    multi_b <- TRUE
  }
  l_idx <- which(nchar(labels) > 0L)
  if (length(l_idx) > 0L) {
    if (!multi_b) {
      labels <- abbreviate(labels, 4)
      labels[l_idx] <- paste(" (", labels[l_idx], ")", sep = "")
      max_l <- max(nchar(labels))
      row_names <- abbreviate(
        row_names,
        minlength = (m_w - max_l),
        strict = TRUE
      )
    } else {
      max_l <- 4L
    }
    row_names <- sprintf(
      paste("%-", (m_w - max_l), "s%", max_l, "s", sep = ""),
      row_names,
      labels
    )
  } else {
    if (!multi_b) {
      row_names <- abbreviate(row_names, minlength = m_w, strict = TRUE)
    } else {
      row_names <- sprintf(paste("%-", m_w, "s", sep = ""), row_names)
    }
  }
  sprintf(paste("%3s%-", m_w, "s", sep = ""), prefix, row_names)
}

# The rows of the constraints, written as a difference that is zero (==) or
# positive (< and >), abbreviated to 41 characters.
format_pe_con <- function(lhs, op, rhs) {
  # unreachable while inequality constraints are refused and equalities are packed
  # nocov start
  m_w <- 41
  out <- character(length(lhs))
  for (i in seq_along(lhs)) {
    if (rhs[i] == "0" && op[i] == ">") {
      con_string <- paste(lhs[i], " - 0", sep = "")
    } else if (rhs[i] == "0" && op[i] == "<") {
      con_string <- paste(rhs[i], " - (", lhs[i], ")", sep = "")
    } else if (rhs[i] != "0" && op[i] == ">") {
      con_string <- paste(lhs[i], " - (", rhs[i], ")", sep = "")
    } else if (rhs[i] != "0" && op[i] == "<") {
      con_string <- paste(rhs[i], " - (", lhs[i], ")", sep = "")
    } else if (rhs[i] == "0" && op[i] == "==") {
      con_string <- paste(lhs[i], " - 0", sep = "")
    } else {
      con_string <- paste(lhs[i], " - (", rhs[i], ")", sep = "")
    }
    con_string <- abbreviate(con_string, m_w, strict = TRUE)
    out[i] <- sprintf(paste("   %-", m_w, "s", sep = ""), con_string)
  }
  out
  # nocov end
}

## ----- Header lines ----------------------------------------------------------

# One line of the header of the estimates table: the name left-aligned in a
# field of `width` characters, the value right-aligned in 10.
pe_header_line <- function(name, value, width = 38L) {
  cat(
    " ",
    sprintf("  %-*s", width, name),
    " ",
    sprintf("  %10s", value),
    "\n",
    sep = ""
  )
}

# The title of the column of a probability, as stats::quantile() names it,
# such as "2.5%" for 0.025.
format_prob <- function(p) {
  paste0(formatC(100 * p, format = "fg", width = 1, digits = 7), "%")
}

## ----- The table -------------------------------------------------------------

# Print the table x by sections. x has lavaan's columns lhs, op, rhs, exo, est,
# and block, group, level, efa and label where the model has them. Every other
# column is printed as it is, under its own name. The numbers of est have nd
# decimals.
print_estimates <- function(
  x,
  nd = 3L,
  group_label = NULL,
  level_label = NULL
) {
  num_format <- paste0("%8.", nd, "f")
  int_format <- "%8d"
  char_format <- "%8s"
  gsections <- c(
    "Latent Variables",
    "Composites",
    "Regressions",
    "Covariances",
    "Intercepts",
    "Thresholds",
    "Variances",
    "Scaling Parameters",
    "Group Weight",
    "R-Square"
  )
  asections <- c("Defined Parameters", "Constraints")
  # The groups and levels of the parameters, as lavaan counts them
  par_rows <- !x$op %in% c("==", "<", ">", ":=")
  ngroups <- 1L
  if (is.null(x$group)) {
    x$group <- rep(1L, length(x$lhs))
  } else {
    ngroups <- length(unique(stats::na.omit(x$group[x$group > 0L & par_rows])))
  }
  nlevels <- 1L
  if (is.null(x$level)) {
    x$level <- rep(1L, length(x$lhs))
  } else {
    nlevels <- length(unique(stats::na.omit(x$level[x$level > 0L & par_rows])))
  }
  # nocov start
  if (is.null(x$block)) {
    x$block <- rep(1L, length(x$lhs))
  }
  # nocov end
  if (is.null(x$label)) {
    x$label <- rep("", length(x$lhs))
  }
  # nocov start
  if (is.null(x$exo)) {
    x$exo <- rep(0L, length(x$lhs))
  }
  # nocov end

  # Every column as text. optional = TRUE keeps names such as "2.5%".
  y <- as.data.frame(
    lapply(x, function(x) {
      if (is.integer(x)) {
        sprintf(int_format, x)
      } else if (is.character(x)) {
        sprintf(char_format, x)
      } else if (is.numeric(x)) {
        sprintf(num_format, x)
      } else {
        x # nocov
      }
    }),
    stringsAsFactors = FALSE,
    optional = TRUE
  )
  y$op <- y$group <- y$rhs <- y$label <- y$exo <- NULL
  y$block <- y$level <- y$efa <- NULL
  y$lower <- y$upper <- NULL
  m <- as.matrix(format.data.frame(y, na.encode = FALSE, justify = "right"))
  rownames(m) <- rep("", nrow(m))
  colnames(m)[colnames(m) == "lhs"] <- ""
  colnames(m)[colnames(m) == "est"] <- "Estimate"
  # Right-align each header over its column. A text column such as Prior can be
  # wider than 8 characters, and print() would put a narrower header at its
  # left.
  col_width <- apply(m, 2L, function(v) max(8L, nchar(v, type = "width")))
  colnames(m) <- paste0(
    strrep(" ", pmax(col_width - nchar(colnames(m), type = "width"), 0L)),
    colnames(m)
  )

  # The dependent variables, whose (co)variances and intercepts are residual
  y_names <- unique(c(
    lavaan::lavNames(x, "eqs.y"),
    lavaan::lavNames(x, "ov.ind"),
    lavaan::lavNames(x, "lv.ind")
  ))

  b <- 0L
  for (g in seq_len(ngroups)) {
    if (ngroups > 1L) {
      cat("\n\n")
      cat("Group ", g, " [", group_label[g], "]:\n", sep = "")
    }
    for (l in seq_len(nlevels)) {
      b <- b + 1L
      ov_names <- lavaan::lavNames(x, "ov", block = b)
      if (nlevels > 1L) {
        cat("\n\n")
        cat("Level ", l, " [", level_label[l], "]:\n", sep = "")
      }
      for (s in gsections) {
        prefix <- NULL
        if (s == "Latent Variables") {
          row_idx <- which(x$op == "=~" & !x$lhs %in% ov_names & x$block == b)
          row_names <- x$rhs[row_idx]
        } else if (s == "Composites") {
          row_idx <- which(x$op == "<~" & x$block == b)
          row_names <- x$rhs[row_idx]
        } else if (s == "Regressions") {
          row_idx <- which(x$op == "~" & x$block == b)
          row_names <- x$rhs[row_idx]
        } else if (s == "Covariances") {
          row_idx <- which(
            x$op == "~~" & x$lhs != x$rhs & !x$exo & x$block == b
          )
          row_names <- x$rhs[row_idx]
          prefix <- rep("", length(row_idx))
          prefix[row_names %in% y_names] <- "  ."
        } else if (s == "Intercepts") {
          row_idx <- which(x$op == "~1" & !x$exo & x$block == b)
          row_names <- x$lhs[row_idx]
          prefix <- rep("", length(row_idx))
          prefix[row_names %in% y_names] <- "  ."
        } else if (s == "Thresholds") {
          row_idx <- which(x$op == "|" & x$block == b)
          row_names <- paste(x$lhs[row_idx], "|", x$rhs[row_idx], sep = "")
        } else if (s == "Variances") {
          row_idx <- which(
            x$op == "~~" & x$lhs == x$rhs & !x$exo & x$block == b
          )
          row_names <- x$rhs[row_idx]
          prefix <- rep("", length(row_idx))
          prefix[row_names %in% y_names] <- "  ."
        } else if (s == "Scaling Parameters") {
          row_idx <- which(x$op == "~*~" & x$block == b)
          row_names <- x$rhs[row_idx]
        } else if (s == "Group Weight") {
          row_idx <- which(x$lhs == "group" & x$op == "%" & x$block == b)
          row_names <- x$rhs[row_idx]
        } else {
          row_idx <- which(x$op == "r2" & x$block == b)
          row_names <- x$rhs[row_idx]
        }
        if (length(row_idx) == 0L) {
          next
        }
        m[row_idx, 1] <- format_pe_names(row_names, x$label[row_idx], prefix)

        if (s %in% c("Latent Variables", "Composites", "Regressions")) {
          m_1 <- pe_two_line_rows(x, m, row_idx, lhs_prefix = NULL)
        } else if (s == "Covariances") {
          lhs_prefix <- rep("", length(row_idx))
          lhs_prefix[x$lhs[row_idx] %in% y_names] <- "."
          m_1 <- pe_two_line_rows(x, m, row_idx, lhs_prefix = lhs_prefix)
        } else if (s == "R-Square") {
          m_1 <- m[row_idx, 1:2, drop = FALSE]
          colnames(m_1) <- colnames(m)[1:2]
          rownames(m_1) <- rep("", NROW(m_1))
        } else {
          m_1 <- m[row_idx, , drop = FALSE]
          colnames(m_1) <- colnames(m)
          rownames(m_1) <- rep("", NROW(m_1))
        }
        cat("\n", s, ":\n", sep = "")
        print(m_1, quote = FALSE)
      }
    }
  }

  for (s in asections) {
    if (s == "Defined Parameters") {
      row_idx <- which(x$op == ":=")
      if (length(row_idx) == 0L) {
        next
      }
      m[row_idx, 1] <- format_pe_names(x$lhs[row_idx], "")
      m_1 <- m[row_idx, , drop = FALSE]
      colnames(m_1) <- colnames(m)
    } else {
      row_idx <- which(x$op %in% c("==", "<", ">"))
      if (length(row_idx) == 0L) {
        next
      }
      # unreachable while inequality constraints are refused and equalities are packed
      # nocov start
      m[row_idx, 1] <- format_pe_con(
        x$lhs[row_idx],
        x$op[row_idx],
        x$rhs[row_idx]
      )
      m[row_idx, 2] <- sprintf(num_format, abs(x$est[row_idx]))
      m_1 <- m[row_idx, 1:2, drop = FALSE]
      colnames(m_1) <- c("", sprintf(char_format, "|Slack|"))
      # nocov end
    }
    rownames(m_1) <- rep("", NROW(m_1))
    cat("\n", s, ":\n", sep = "")
    print(m_1, quote = FALSE)
  }
  cat("\n")
  invisible(m)
}

# The rows of a section with a left-hand side (such as "visual =~"), printed
# on a line of its own above its first row. A left-hand side that repeats is
# printed once.
pe_two_line_rows <- function(x, m, row_idx, lhs_prefix = NULL) {
  nel <- length(row_idx)
  m_1 <- matrix("", nrow = nel * 2, ncol = ncol(m))
  colnames(m_1) <- colnames(m)
  rownames(m_1) <- rep("", NROW(m_1))
  if (is.null(x$efa)) {
    lhs <- paste(x$lhs[row_idx], x$op[row_idx])
  } else {
    # unreachable while efa() blocks are refused
    # nocov start
    lhs <- paste(x$lhs[row_idx], x$op[row_idx], x$efa[row_idx])
    # nocov end
  }
  lhs_idx <- seq(1, nel * 2L, 2L)
  rhs_idx <- seq(1, nel * 2L, 2L) + 1L
  if (is.null(lhs_prefix)) {
    lhs_prefix <- rep("", length(lhs))
  }
  m_1[lhs_idx, 1] <- sprintf("%1s%-15s", lhs_prefix, lhs)
  m_1[rhs_idx, ] <- m[row_idx, ]
  if (nel > 1L) {
    del_idx <- integer(0)
    old_lhs <- ""
    for (i in seq_len(nel)) {
      if (lhs[i] == old_lhs) {
        del_idx <- c(del_idx, lhs_idx[i])
      }
      old_lhs <- lhs[i]
    }
    if (length(del_idx) > 0L) {
      m_1 <- m_1[-del_idx, , drop = FALSE]
    }
  }
  m_1
}
