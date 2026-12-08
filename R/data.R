#' Law School Admission Test, Section 6
#'
#' The answers of 1000 people to the five items of Section 6 of the Law School
#' Admission Test (LSAT), a classic example of item response theory.
#'
#' @format A data frame with 1000 rows and five columns, `y1` to `y5`, one for
#'   each item. An answer is 1 (right) or 0 (wrong). The rows are in the order
#'   of the response patterns, from 00000 to 11111.
#'
#' @source Bock, R. D., & Lieberman, M. (1970). Fitting a response model for
#'   *n* dichotomously scored items. *Psychometrika*, *35*(2), 179--197.
#'
#' @seealso [acfa()], [irt_parameters()]
#'
#' @examples
#' colMeans(lsat6)
#' \donttest{
#' fit <- acfa("ability =~ y1 + y2 + y3 + y4 + y5", lsat6, ordered = TRUE,
#'             std.lv = TRUE, link = "logit", silent = TRUE)
#' irt_parameters(fit)
#' }
"lsat6"
