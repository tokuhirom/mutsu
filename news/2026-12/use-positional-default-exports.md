`use Module "arg"` passes its positional arguments to `sub EXPORT` and
only imports ordinary declarations tagged `MANDATORY` or explicitly
requested by the caller. Use `:DEFAULT` to include the default exports. (#20688)
