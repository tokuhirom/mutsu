# A `my $x` no longer makes a bare call of an imported `x` undeclared

fez failed on every run after the first with "Undeclared routine: user-config" (#22183). `Fez::CLI` calls the imported `user-config` as a bare term and, in another routine, declares `my $user-config`. The source-order term check judges the module's cached, lowered tree on a warm load. A lowered `my $user-config` is named `user-config`, the same spelling a sigilless `my \user-config` has, so the check took it for a term declared after the call.

The check now treats a declaration as a term only when it is one: a sigilless variable, a `constant`, or a term the compiler marked. fez's `t/02-checkbuild.t` passes again.
