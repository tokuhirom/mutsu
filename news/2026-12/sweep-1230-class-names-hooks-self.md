# Four distributions load again: PDF::Class, LibTmux, PDF and Qwiratry

The fez sweep of 2026-12-29 found four regressions, each with its own cause.

- **PDF::Class**: the `compose` hook of an attribute may supply a method that a
  role requires (`$package.^add_method($name, …) unless $package.^can($name)`).
  `.can` and `.^can` found the role's stub, the hook added nothing, and the
  class was refused with "Method 'type' must be implemented by …".
- **PDF**: `.can` in such a hook also saw accessors that are composed later,
  and an `is rw` method ending in `self.AT-KEY('a', :check)` lost track of
  which arguments are positional ("Too many positionals passed").
- **LibTmux**: a parameter typed by an imported class with the name of a core
  class, with that class as its default (`Cancellation :$c = Cancellation`),
  was refused as "Default value '(Cancellation)' will never bind".
- **Qwiratry**: with an enum key called `self` in scope, `self` in a closure or
  an inner `sub` of a method read the key instead of the invocant.

Two more files of that sweep depend on the load of the runner through races of
their own (`HTTP::Core` t/12, `ParaSeq` t/15); the sweep now runs them alone.
