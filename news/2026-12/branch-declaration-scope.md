# A `my` in an `if` branch no longer hides the outer variable afterwards

`sub f($p) { my $q = 1; if $p { my $q = 3 }; $q }` answered 3 instead of 1. In a routine compiled by the typed tier, a variable declared in a branch replaced an outer one of the same name for the rest of the routine.
