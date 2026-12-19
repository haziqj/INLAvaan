# the error says what is refused, why, and what to use instead

    Code
      acfa(mod, hs_ord)
    Condition
      Error in `INLAvaan::inlavaan()`:
      ! INLAvaan cannot fit this model of ordinal or binary data.
      x `x1`, `x2`, and `x3` are ordered factors in `data`.
      x `x1`, `x2`, and `x3` do not have two categories.
      i This version fits factor models whose items are all binary, also with covariates that predict the factors. More models of ordinal data come in a later release.
      i For now, fit the model with lavaan (for example with `estimator = "WLSMV"`) or blavaan.

