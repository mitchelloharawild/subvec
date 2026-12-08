# comparing positions of a scalar furled vector points to the generics

    Code
      vctrs::vec_equal(sv, sv)
    Condition
      Error:
      ! Can't match positions of a <subvec> of <wordbag>.
      i By default, positions are identified by their furled elements, and vctrs treats <wordbag> as a scalar, not a vector.
      i Define a `subvec::sv_subequal()` method for <wordbag>, or give it a `vctrs::vec_proxy()` method so vctrs treats it as a vector.

