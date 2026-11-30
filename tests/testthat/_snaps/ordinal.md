# the error says what is refused, why, and what to use instead

    Code
      acfa(mod, hs_ord)
    Condition
      Error in `INLAvaan::inlavaan()`:
      ! This version of INLAvaan does not fit ordinal or binary indicators.
      x `x1`, `x2`, and `x3` are ordered factors in `data`.
      i Support for them returns in a later release, with a new method.
      i For now, fit the model with lavaan (for example with `estimator = "WLSMV"`) or blavaan.

