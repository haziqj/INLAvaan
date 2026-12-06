# The messages of `expr` muffled, except those of class `class` or whose text
# matches `regexp`. A test that checks for one message of a fit, which needs
# silent = FALSE, keeps the test log free of the fit's progress lines.
muffle_messages_except <- function(expr, class = NULL, regexp = NULL) {
  withCallingHandlers(
    expr,
    message = function(m) {
      keep <- (!is.null(class) && inherits(m, class)) ||
        (!is.null(regexp) && grepl(regexp, conditionMessage(m)))
      if (!keep) {
        tryInvokeRestart("muffleMessage")
      }
    }
  )
}
