# lavaan's open parser handles chained modifiers and indexed variable names.
# Register prior() only while parsing. The registry belongs to the whole R
# session, including any other packages that extend lavaan.
with_prior_modifier <- function(model, expr) {
  if (!is.character(model) || !any(grepl("prior", model, fixed = TRUE))) {
    return(force(expr))
  }
  mods <- lavaan::lav_parse_options()$modifiers
  prior <- mods[mods$mod == "prior", , drop = FALSE]
  if (!nrow(prior)) {
    lavaan::lav_parse_options(
      "INLAvaan",
      modifiers = data.frame(mod = "prior", side = "r", expect = "char")
    )
    on.exit(lavaan::lav_parse_options("INLAvaan"), add = TRUE)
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
  with_prior_modifier(
    model,
    lavaan::lavParseModelString(
      paste(model, collapse = "\n"),
      as_data_frame,
      "open"
    )
  )
}
