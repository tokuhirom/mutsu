# Role bodies run once, in source order, after a run-time statement

A class that composes a role after a run-time statement (`my $o = 42 but RM;`) joins the BEGIN prologue, as in rakudo. The prologue also holds the static half of every earlier `my` declaration (`my $o;`). The type-shell pass counted that bare declaration as code, so the class was shelled ahead of the prologue. Its role's body ran there, before the classes declared earlier, and then a second time at the declaration itself.

A variable declaration with no initializer, or with a literal one, now counts as running no user code, so no shell is emitted for it. Separately, a forward shell no longer uses up the composition memo of a role's ancestors (`role Inner does Outer`), so the real declaration still runs `Outer`'s body (#20001).
