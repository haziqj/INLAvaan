.onLoad <- function(libname, pkgname) {
  ns <- asNamespace(pkgname) # nocov
  # Bind the unexported lavaan internals once per session; see
  # R/lavaan-unexported.R for why this happens at load time rather than
  # through `:::` at the call sites.
  resolve_lavaan_internals(ns) # nocov
  # A refresh that fails must not stop the load. It fails when an out-of-date
  # blavaan was loaded first, because that brings an old copy of lavaan's class.
  suppressWarnings(try(refresh_class("INLAvaan", ns), silent = TRUE)) # nocov
}

# R stores the slots of lavaan's class in ours when INLAvaan is built. When
# lavaan has deleted a slot since then, every fit would stop with an error until
# INLAvaan is built again. So a class that is out of date is defined again, from
# the lavaan of the session. A slot of our own would have to be added here too.
refresh_class <- function(class, where) {
  own <- methods::getClassDef(class, where, inherits = FALSE)
  parent <- methods::getClassDef(
    "lavaan",
    asNamespace("lavaan"),
    inherits = FALSE
  )
  if (!identical(methods::getSlots(own), methods::getSlots(parent))) {
    methods::setClass(class, contains = "lavaan", where = where)
  }
  invisible()
}
