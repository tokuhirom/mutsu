# Imported multi subs bind their winner on the light path

A call to a multi sub imported from a `unit module` (`use Mod; f(...)`) goes through the
module's dispatcher value. Its winner always ran through the general closure call and the
general binder, while the same call made inside the module took the light bind. The winner
now takes the light bind too, when it is declared at a unit's top level and its body builds
no closure and reaches no routine by name (bar `callsame` and kin), so nothing the general
call's captured env would answer is read. Its unit must be the current one or a settled
loaded module. Winners that call a routine, read a module lexical, close over a method's
`self`, or are wrapped keep the general call.

Anton's 1D-integrals benchmark calls `numerical(1 / $point, ...)` from
Math::NIntegrate::Utilities on every integrand evaluation. That call drops from 44.8k to
26.2k instructions (3.8 µs wall, from 4.9 µs), against 22.9k for the same call made inside
the module (#22860).
