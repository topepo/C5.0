# as.party uses the data argument

    Code
      as.party(mods$xy)
    Condition
      Error in `as.party()`:
      ! The training set could not be found.
      i Use the `data` argument to supply the data.
      Caused by error:
      ! object 'local_x' not found

---

    Code
      as.party(mods$xy, data = x_only[, 1:2])
    Condition
      Error in `as.party()`:
      ! `data` is missing columns `f1` and `f2`.

---

    Code
      as.party(mods$formula, data = x_only[, 1:2])
    Condition
      Error in `as.party()`:
      ! `data` is missing columns `f1` and `f2`.

---

    Code
      as.party(mods$formula, data = as.matrix(x_only))
    Condition
      Error in `as.party()`:
      ! `data` must be a data frame, not a character matrix.

# as.party checks the model type and the trial

    Code
      as.party(C5.0(y ~ ., data = dat, rules = TRUE))
    Condition
      Error in `as.party()`:
      ! Only tree models can be converted, not rule-based models.

---

    Code
      as.party(mod, trial = -1)
    Condition
      Error in `as.party()`:
      ! `trial` must be a whole number that is zero or larger, not -1.

---

    Code
      as.party(mod, trial = "1")
    Condition
      Error in `as.party()`:
      ! `trial` must be a whole number that is zero or larger, not "1".

# plot.C5.0 errors for rules model

    Code
      plot(mod)
    Condition
      Error in `plot()`:
      ! Only tree models can be plotted, not rule-based models.

# plot.C5.0 errors on invalid subtree

    Code
      plot(mod, subtree = 9999)
    Condition
      Error in `plot()`:
      ! `subtree` must be between 0 and 6, not 9999.

# plot.C5.0 warns when using trials instead of trial

    The option `trials` was passed and will be ignored.
    i Did you mean to use `trial`?

