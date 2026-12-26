# A module with `#|` comments loads faster

Loading a module that has declarator comments (`#|`, `#=`) built the object
each comment describes for `$=pod`. It built one for every routine, method and
attribute of the module, copying each body, although only the documented ones
can be asked for. Now only the documented ones are built.
