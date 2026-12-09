# A regex interpolates an enclosing package's `our` scalar

A bare `$name` in a regex now resolves an enclosing package's `our $name`, as a plain read of `$name` in the same place does. Three places were affected:

- a grammar token run through `.parse` (`token block_marker { $block_marker }`);
- a regex in a method of the class that declares the variable;
- an `our sub` called from outside its module.

The package-chain fallback of regex interpolation asked for `$name` under its sigil, while package keys carry none. A regex literal's capture list also ignored the name's upvalue, which is the way a method's plain reads find the class body's `our` alias. The capture now reads that binding the way `GetUpvalue` does.

This unblocks TestML and YAML: every test file of both now matches rakudo.
