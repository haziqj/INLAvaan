#' @exportS3Method print inlavaan_internal
print.inlavaan_internal <- function(x, digits = 3, ...) {
  print(round(x$coefficients, digits))
  invisible(x)
}

# The header of a wiggle fit says how many parameters a normal prior holds
# close to another (see R/wiggle.R), under the number of model parameters and
# aligned with it, because the relaxed equalities add to that number.
add_wiggle_count <- function(garb, pt) {
  n <- length(wiggle_follower_rows(pt))
  i <- grep("Number of model parameters", garb, fixed = TRUE)[1L]
  if (n == 0L || is.na(i)) {
    return(garb)
  }
  label <- "  Number of approximate equalities"
  line <- paste0(label, formatC(n, width = nchar(garb[i]) - nchar(label)))
  append(garb, line, after = i)
}

show_inlavaan <- function(object) {
  inlavaan_version <- object@external$inlavaan_internal$version
  lavaan_version <- object@version[1]
  class(object) <- "lavaan"
  garb <- capture.output(tmp <- show(object))
  tmp$test <- NULL
  garb <- capture.output(tmp)
  garb <- gsub("lavaan", "INLAvaan", garb)
  if (is.null(inlavaan_version)) {
    # Fits saved by older versions did not record the package version.
    inlavaan_version <- as.character(utils::packageVersion("INLAvaan"))
  }
  garb <- gsub(lavaan_version, inlavaan_version, garb, fixed = TRUE)
  garb <- add_wiggle_count(garb, object@external$inlavaan_internal$partable)
  # lavaan's header says that the fit "ended normally" when the optimiser
  # converged. After a fit-time diagnostics warning that would read as an
  # all-clear, so the line says how many issues the warning flagged.
  n_flagged <- object@external$inlavaan_internal$n_flagged %||% 0L
  if (n_flagged > 0L) {
    garb <- sub(
      "ended normally after (.*)$",
      paste0(
        "ended after \\1; ",
        n_flagged,
        if (n_flagged == 1L) " issue" else " issues",
        " flagged"
      ),
      garb
    )
  }
  cat(paste0(garb, collapse = "\n"))
  cat("\n\n")

  ## ----- Print marginal log-likelihood and ppp -------------------------------
  show_ppp <- has_test(object@external$inlavaan_internal, "ppp")

  cat(
    "Model Test (User Model):\n\n",
    sprintf("  %-38s", "Marginal log-likelihood"),
    sprintf("  %10.3f", object@Fit@test$mloglik$stat),
    "\n"
  )

  if (isTRUE(show_ppp)) {
    ppp_label <- if (object@Data@nlevels > 1L) {
      "PPP (Chi-square, experimental)"
    } else if (is_binary_fit(object@external$inlavaan_internal)) {
      "PPP (M2, items and pairs)"
    } else {
      "PPP (Chi-square)"
    }
    cat(
      sprintf("   %-38s", ppp_label),
      sprintf("  %10.3f", object@Fit@test$ppp$stat),
      "\n"
    )
    m2 <- object@external$inlavaan_internal$m2
    if (!is.null(m2)) {
      cat(
        sprintf("   %-38s   %10.3f \n", "M2 at the posterior mode", m2$stat),
        sprintf("   %-38s   %10d \n", "Degrees of freedom", as.integer(m2$df)),
        sprintf("   %-38s   %10.3f \n", "P-value (Chi-square)", m2$pvalue),
        sep = ""
      )
    }
  }
}

#' @name show
#' @rdname INLAvaan-class
#' @aliases show,INLAvaan-method
#' @export
setMethod("show", "INLAvaan", show_inlavaan)
