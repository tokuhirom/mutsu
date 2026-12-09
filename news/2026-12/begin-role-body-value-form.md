# A value-form BEGIN in a role body keeps its effects

A value-form `BEGIN` in a role body (`role L { my $t = BEGIN do { @i.push(1); 5 } }`)
ran at parse time, but what it left in the unit's variables was lost: its
replay stayed in the role body, which runs per composition and never at the
unit's level. The prologue lowering now lifts a role body's value-form `BEGIN`
as it already lifted a statement-form one, so `@i` holds the push, as on
rakudo, and the role body's variable reads the value. #20555, ADR-20414.
