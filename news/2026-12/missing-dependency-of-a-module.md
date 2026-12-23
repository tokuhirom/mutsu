# A module whose dependency is missing says so

When a module was found but one of its own dependencies was not, the program
could die with `Redeclaration of routine` on a routine of that module: the
module was loaded a second time over what the failed load had declared. The
missing module is reported now, as `Could not find ... in:`.
