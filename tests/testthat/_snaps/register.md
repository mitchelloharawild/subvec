# sv_register() errors for a class built on an outdated copy of class_subvec

    Code
      sv_register(old_sub)
    Condition
      Error:
      ! oldpkg was installed with an older version of subvec.
      i Packages copy the subvec class when they're installed, and this copy no longer matches.
      i Reinstall oldpkg to use it with subvec <version>.

