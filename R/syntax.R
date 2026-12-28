# lavaan's open parser handles chained modifiers and indexed variable names.
# Register prior() only while parsing. The registry belongs to the whole R
# session, including any other packages that extend lavaan.
with_prior_modifier <- function(model, expr) {
  if (!is.character(model) || !any(grepl("prior", model, fixed = TRUE))) {
    return(force(expr))
  }
  # Ignore variable names, quoted labels and comments. In particular a
  # different package's prior() must not affect a variable like prior_score.
  code <- gsub(
    r"('[^']*'|"[^"]*"|[#!][^\n]*)",
    " ",
    paste(model, collapse = "\n"),
    perl = TRUE
  )
  call <- "(?<![[:alnum:]_.])prior\\s*\\("
  if (!grepl(call, code, perl = TRUE)) {
    return(force(expr))
  }
  # lavaan reads c(prior(...), prior(...)) as labels, losing the priors.
  if (grepl(paste0("\\bc\\s*\\([^()]*", call), code, perl = TRUE)) {
    cli_abort(
      "Supply group priors together in one {.code prior()} modifier, e.g.
       {.code prior('normal(0,1)', 'normal(0,2)')}.",
      class = "inlavaan_prior_modifier"
    )
  }
  mods <- lavaan::lav_parse_options()$modifiers
  prior <- mods[mods$mod == "prior", , drop = FALSE]
  if (!nrow(prior)) {
    lavaan::lav_parse_options(
      "INLAvaan.prior",
      modifiers = data.frame(mod = "prior", side = "r", expect = "char")
    )
    on.exit(lavaan::lav_parse_options("INLAvaan.prior"), add = TRUE)
  } else if (!all(prior$side == "r" & prior$expect == "char")) {
    cli_abort(
      "The {.code prior()} modifier registered by {.pkg {prior$pkg}} is
       incompatible with INLAvaan. It must accept a character string on
       the right-hand side.",
      class = "inlavaan_prior_modifier"
    )
  }
  force(expr)
}

# Parse just the syntax for the preliminary checks. The positional arguments
# of lavParseModelString() have different names across lavaan versions.
parse_model <- function(model, as_data_frame = TRUE) {
  model <- tidy_quoted_labels(model)
  with_prior_modifier(
    model,
    lavaan::lavParseModelString(
      paste(model, collapse = "\n"),
      as_data_frame,
      "open"
    )
  )
}

# lavaan matches the text of equal() and label() exactly. The open parser keeps
# the spaces inside the quotes, so equal('f =~ x2') would name a new label and
# leave the parameter free. Drop the spaces, as the old parser did.
tidy_quoted_labels <- function(model) {
  if (!is.character(model) || !any(grepl("equal|label", model))) {
    return(model)
  }
  quoted <- r"('[^']*'|"[^"]*")"
  call <- paste0(
    r"((?<![[:alnum:]_.])(?:equal|label)\s*(\((?:[^()'"]++|)",
    quoted,
    "|(?1))*\\))"
  )
  tidy <- function(x, pattern, f) {
    at <- gregexpr(pattern, x, perl = TRUE)
    regmatches(x, at) <- lapply(regmatches(x, at), f)
    x
  }
  no_space <- function(x) gsub("[[:space:]]", "", x)
  tidy(paste(model, collapse = "\n"), call, function(calls) {
    vapply(calls, tidy, character(1), quoted, no_space, USE.NAMES = FALSE)
  })
}
