## ----- Themed output ---------------------------------------------------------

# INLAvaan's own messages, notes and progress lines look like the engine's:
# the symbols and colours of the engine's theme (theme_colours(), which the
# option INLAvaan.theme changes), written where cli writes its own messages
# (emit()). Errors and warnings keep cli's own colours.

# Use cli for the formatting and base R to signal the conditions. The functions
# of the same names in cli need rlang, which cli only suggests. The engine's
# abort() and warn() give their conditions classes that engine_call() handles
# separately. Keep INLAvaan's conditions distinct from those.
cli_abort <- function(
  message,
  ...,
  class = NULL,
  call = sys.call(sys.parent()),
  .internal = FALSE,
  .envir = parent.frame()
) {
  if (.internal) {
    message <- c(
      message,
      "i" = "This is an internal error. Please report it to the INLAvaan authors."
    )
  }
  text <- cli::format_error(message, .envir = .envir)
  stop(errorCondition(
    text,
    ...,
    class = c(class, "inlavaan_error"),
    call = call
  ))
}

cli_warn <- function(message, class = NULL, .envir = parent.frame()) {
  text <- cli::format_warning(message, .envir = .envir)
  warning(warningCondition(text, class = c(class, "inlavaan_warning")))
}

# The bullets of cli_bullets() in the theme's colours
theme_bullets <- function() {
  list(
    ".bullets .bullet-i" = list(
      before = function(x) paste0(col_accent(cli::symbol$info), " ")
    ),
    ".bullets .bullet-v" = list(
      before = function(x) paste0(col_ok(cli::symbol$tick), " ")
    ),
    ".bullets .bullet-!" = list(
      before = function(x) paste0(col_warn("!"), " ")
    ),
    ".bullets .bullet-x" = list(
      before = function(x) paste0(col_fail(cli::symbol$cross), " ")
    )
  )
}

# A cli bullets message, interpolated in `.envir`, wrapped to the console and
# formatted in the theme, as a character vector of lines
format_bullets <- function(message, .envir = parent.frame()) {
  force(.envir)
  cli::cli_fmt({
    cli::cli_div(theme = theme_bullets())
    cli::cli_bullets(message, .envir = .envir)
  })
}

# Signal a message condition and, unless a handler muffles it, write it where
# cli writes its messages, as emit() does
signal_message <- function(cnd) {
  withRestarts(
    {
      signalCondition(cnd)
      cat(conditionMessage(cnd), file = cli::cli_output_connection(), sep = "")
    },
    muffleMessage = function() NULL
  )
  invisible()
}

# In place of cli_inform(): the same message, with `class` added to the
# condition, in the theme and on the stream of the engine's lines
inform_msg <- function(message, class = NULL, .envir = parent.frame()) {
  lines <- format_bullets(message, .envir = .envir)
  signal_message(structure(
    class = c(class, "message", "condition"),
    list(message = paste0(paste(lines, collapse = "\n"), "\n"), call = NULL)
  ))
}

# A grey note with the theme's i, for print methods, as lines
note_lines <- function(text) {
  note <- col_muted(text)
  format_bullets(c("i" = "{note}"))
}

# End a cli_progress_step() of the calling function with the engine's line:
# the step's own line is cleared, and `text` (a cli template, interpolated in
# `.envir`) ends it with the time since `start` (from elapsed())
progress_step_done <- function(text, start, .envir = parent.frame()) {
  cli::cli_progress_done(.envir = .envir, result = "clear")
  progress_done(
    progress_new(show = TRUE),
    cli::format_inline(text, .envir = .envir),
    elapsed() - start
  )
}

# FUN(i) for i in 1, ..., n, in a list, with the engine's progress lines:
# `running` and the item count while it runs, and `done` with the time at the
# end
lapply_progress <- function(n, FUN, running, done) {
  p <- progress_new(show = TRUE)
  start <- elapsed()
  progress_start(p, paste(running, pb_item), total = n)
  out <- vector("list", n)
  for (i in seq_len(n)) {
    out[[i]] <- FUN(i)
    progress_tick(p)
  }
  progress_done(p, done, elapsed() - start)
  out
}

# A count of draws in a progress line, highlighted, with commas between the
# thousands (1,000 and 1,000,000) and never in scientific notation. The decimal
# mark is given, because format() warns when it is the same character as the
# big mark, which it is by default under options(OutDec = ",").
hl_count <- function(n) {
  hl(format(
    n,
    big.mark = ",",
    decimal.mark = ".",
    scientific = FALSE,
    trim = TRUE
  ))
}
