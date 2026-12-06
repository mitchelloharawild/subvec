# computations error by default, pointing at sv_apply() and sv_compute()

    Code
      mean(sv)
    Condition
      Error:
      ! Can't compute `mean()` for a <subvec> of <mock_mvn>.
      i The data of a subvec is an index into its furled objects, not their values.
      i Compute on the furled objects with `subvec::sv_apply()`, or implement a `subvec::sv_compute()` method for <mock_mvn> to support `mean()`.
    Code
      sv + 1
    Condition
      Error:
      ! Can't compute `+` for a <subvec> of <mock_mvn>.
      i The data of a subvec is an index into its furled objects, not their values.
      i Compute on the furled objects with `subvec::sv_apply()`, or implement a `subvec::sv_compute()` method for <mock_mvn> to support `+`.

