################################################################################
#
# Output settings shared by every vignette and article. Each document sources
# this file in a hidden chunk at its top.
#
################################################################################

# Output fits the 82-column code boxes of the pkgdown site with knitr's "#> "
options(width = 79)

# knitr puts "Warning: " before the first line of a warning. Write "Warning
# message:" on a line of its own instead, as the console does, so the text
# keeps the full width.
local({
  hook <- knitr::knit_hooks$get("warning")
  knitr::knit_hooks$set(warning = function(x, options) {
    p <- paste0(options$comment, " ")
    x <- sub(
      paste0(p, "Warning: "),
      paste0(p, "Warning message:\n", p),
      x,
      fixed = TRUE
    )
    hook(x, options)
  })
})
