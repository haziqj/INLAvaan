# Approximate equality constraints, as blavaan's `wiggle` and `wiggle.sd`. A
# wiggle set is two or more free parameters that one equality class holds
# equal. Its first row in the parameter table, the anchor, keeps its own prior.
# Each other row, a follower, becomes a free parameter of its own with the
# prior normal(anchor, wiggle.sd) in place of its own prior and of the
# equality. The fitted table marks the followers with two columns:
# `wiggle_anchor` (the row of the anchor, 0 elsewhere) and `wiggle_sd` (NA
# elsewhere). Fits without wiggle, and fits saved before the columns existed,
# have neither.

## ----- Marked rows -------------------------------------------------------------

# The rows of the followers of the wiggle sets
wiggle_follower_rows <- function(pt) {
  if (is.null(pt$wiggle_anchor)) {
    return(integer(0))
  }
  which(pt$wiggle_anchor > 0L)
}

# The rows of the wiggle sets: the followers and their anchors
wiggle_set_rows <- function(pt) {
  fol <- wiggle_follower_rows(pt)
  sort(unique(c(fol, pt$wiggle_anchor[fol])))
}
