# A class derived from Failure constructs itself

`class F is Failure {}` inherits `Failure.new($exception)`, and in rakudo
`F.new(...)` gives an `F`. mutsu built a plain `Failure`, so the subclass's
methods were missing. Once #20043 taught the Failure checks to accept a
subclass, an unhandled `F` also threw its exception at a call of the subclass's
own methods and accessors (#20062).

`Failure.new` on a class derived from `Failure` now builds the Failure's state
on an instance of that class, as rakudo's `nqp::create(self)` does: no BUILD,
TWEAK or attribute default of the subclass runs, and a named argument is
ignored. A subclass that declares its own `new` keeps it. `F.bless(:exception(...))`
runs the subclass's construction and seeds the Failure's state. An unhandled
subclass instance answers its class's own methods and accessors before the
Failure's "throw on any other method" fallback.
