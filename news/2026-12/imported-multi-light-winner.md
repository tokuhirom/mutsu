# Imported multi subs bind their winner on the light path

A call to a multi sub imported from a `unit module` (`use Mod; f(...)`) goes through the
module's dispatcher value. Its winner always ran through the general closure call and the
general binder, while the same call made inside the module took the light bind. The winner
now takes the light bind too, when its body builds no closure and names no routine called
like the family, so the `&f` the general call binds for it is never read. Its unit must be
the current one or a settled loaded module. Winners that call the family by name, read a
module lexical, or are wrapped keep the general call.

Anton's 1D-integrals benchmark calls `numerical(1 / $point, ...)` from
Math::NIntegrate::Utilities on every integrand evaluation. That call drops from 44.8k to
26.2k instructions (3.8 µs wall, from 4.9 µs), against 22.9k for the same call made inside
the module (#22860).
