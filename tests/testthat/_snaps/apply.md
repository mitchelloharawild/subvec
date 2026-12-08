# computations error for non-list furled vectors, pointing to subclasses

    Code
      mean(sv)
    Condition
      Error:
      ! Can't compute `mean()` for a <subvec> of <mock_mvn>.
      i The data of a subvec is an index into its furled objects, not their values.
      i Define a `mean()` method for a subclass of `class_subvec` (e.g. with `subvec::sv_apply_fn()`), or compute on the furled objects with `subvec::sv_apply()`.
    Code
      sv + 1
    Condition
      Error:
      ! Can't compute `+` for a <subvec> of <mock_mvn>.
      i The data of a subvec is an index into its furled objects, not their values.
      i Define a `+` method for a subclass of `class_subvec` (e.g. with `subvec::sv_apply_fn()`), or compute on the furled objects with `subvec::sv_apply()`.

