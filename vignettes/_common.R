################################################################################
#
# Output settings shared by every vignette and article. Each document sources
# this file in a hidden chunk at its top.
#
################################################################################

# Output fits the 85-column code boxes of the pkgdown site with knitr's "#> ".
# print() splits a table at its width, so 82 keeps the Prior column of
# summary() on the line of its row.
options(width = 82)

# Plots fill the width of the page, centred
knitr::opts_chunk$set(out.width = "100%", fig.align = "center")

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
