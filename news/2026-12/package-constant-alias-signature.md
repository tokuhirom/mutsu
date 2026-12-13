# A package's type alias names its own type in the package's signatures

Inside a `module` block, a routine whose signature used a `my constant`
alias of a type declared in the same block
(`my constant Thing = Inner::Thing; our multi f(Thing:D $x)`) kept the
spelling `Thing`, which was later resolved in whatever scope asked: a caller
with its own `Thing` changed both the routine's reflected signature and its
multi dispatch (#21638). The declaration-only pass that installs a package's
routines before its body runs now leaves such a routine family to the
package body, which resolves the alias where it is declared.
