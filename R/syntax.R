# lavaan's open parser handles chained modifiers and indexed variable names.
# Register prior() only while parsing. The registry belongs to the whole R
# session, including any other packages that extend lavaan.
with_prior_modifier <- function(model, expr) {
  if (!is.character(model)) {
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
  check_group_modifiers(code)
  check_mixed_values(code)
  if (!grepl("(?<![[:alnum:]_.])prior\\s*\\(", code, perl = TRUE)) {
    return(force(expr))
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

# lavaan reads c(prior(...), prior(...)) as labels and c(start(...), start(...))
# as fixed values, and says nothing.
check_group_modifiers <- function(code) {
  groups <- r"((?<![[:alnum:]_.])c\s*(\((?:[^()]++|(?1))*\)))"
  inner <- r"((?<![[:alnum:]_.])(prior|start|lower|upper)\s*\()"
  calls <- unlist(regmatches(code, gregexpr(groups, code, perl = TRUE)))
  calls <- unlist(regmatches(calls, gregexpr(inner, calls, perl = TRUE)))
  if (length(calls)) {
    name <- sub("\\s*\\($", "", calls[1L])
    cli_abort(
      c(
        "{.code {name}()} cannot be used inside {.code c()}.",
        "i" = "Give the values of the groups in one modifier, for example
               {.code prior('normal(0,1)', 'normal(0,2)')} or
               {.code start(0.5, 0.7)}."
      ),
      class = "inlavaan_prior_modifier"
    )
  }
}

# lavaan reads the number in c(1, b)*x2 as a label, and frees the parameter. In
# a definition with `:=`, c() is the function of R.
check_mixed_values <- function(code) {
  code <- gsub(
    r"((?m):=[^\n;]*(?:\n[^\n;~=:<>|]*$)*)",
    "",
    code,
    perl = TRUE
  )
  calls <- gregexpr(
    r"((?<![[:alnum:]_.])c\s*\([^()]*\)(?=\s*\*))",
    code,
    perl = TRUE
  )
  for (call in unlist(regmatches(code, calls))) {
    values <- trimws(strsplit(gsub("^c\\s*\\(|\\)$", "", call), ",")[[1L]])
    values <- values[!values %in% c("", "NA")]
    number <- grepl("^[-+]?[.]?[0-9]", values)
    if (any(number) && !all(number)) {
      cli_abort(
        c(
          "{.code {call}} mixes numbers and labels.",
          "i" = "Give them in two modifiers, for example
                 {.code c(1, NA)*x + c(NA, b)*x}."
        ),
        class = "inlavaan_mixed_values"
      )
    }
  }
}

# Parse just the syntax for the preliminary checks. The positional arguments
# of lavParseModelString() have different names across lavaan versions.
parse_model <- function(model, as_data_frame = TRUE) {
  model <- tidy_syntax(model)
  with_prior_modifier(
    model,
    lavaan::lavParseModelString(
      paste(model, collapse = "\n"),
      as_data_frame,
      "open"
    )
  )
}

# Rewrite the few layouts that the old parser of lavaan accepted and the open
# parser does not. A line can start with a plus and a number, as in `+1*t2`, and
# the label of a block can have a hyphen or start with a digit, as in
# `group: Grant-White` and `group: 7th`.
#
# lavaan matches the text of equal() and label() exactly. The open parser keeps
# the spaces inside the quotes, so equal('f =~ x2') would name a new label and
# leave the parameter free. Drop the spaces, as the old parser did, also inside
# c() and rv() and in a quoted label before a `*`. Comments are left as they
# are, because an apostrophe in one does not open a quote, and so are all other
# quoted strings, such as those of prior().
tidy_syntax <- function(model) {
  if (!is.character(model)) {
    return(model)
  }
  model <- gsub("(?m)^(\\s*\\+)(?=[.0-9])", "\\1 ", model, perl = TRUE)
  model <- gsub(
    r"((?mi)^(\s*(?:group|level|block|class)[ \t]*:[ \t]*)(?=[0-9]\w*[a-z_]|[^\s'"#!;]*[^\w.\s'"#!;=])([^\s'"#!;=][^\s'"#!;]*)(?=[ \t\r]*(?:$|[#!;])))",
    "\\1'\\2'",
    model,
    perl = TRUE
  )
  # lavaan reads curly quotes as straight ones
  model <- gsub("[\u201c\u201d]", "\"", model)
  model <- gsub("[\u2018\u2019]", "'", model)
  if (!any(grepl("['\"]", model))) {
    return(model)
  }
  comment <- "[#!][^\n]*(*SKIP)(*FAIL)|"
  quoted <- r"((?:'[^']*'|"[^"]*"))"
  call <- paste0(
    comment,
    r"((?<![[:alnum:]_.])(?:equal|label|c|rv)\s*(\((?:[^()'"#!]++|[#!][^\n]*+|)",
    quoted,
    "|(?1))*\\))|",
    quoted,
    "(?=\\s*\\*)|",
    quoted,
    "(*SKIP)(*FAIL)"
  )
  tidy <- function(x, pattern, f) {
    at <- gregexpr(pattern, x, perl = TRUE)
    regmatches(x, at) <- lapply(regmatches(x, at), f)
    x
  }
  no_space <- function(x) gsub("[[:space:]]", "", x)
  tidy(paste(model, collapse = "\n"), call, function(calls) {
    vapply(
      calls,
      tidy,
      character(1),
      paste0(comment, quoted),
      no_space,
      USE.NAMES = FALSE
    )
  })
}
