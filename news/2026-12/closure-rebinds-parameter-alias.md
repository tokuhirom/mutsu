# A closure can rebind a variable bound to a parameter

After `my $r := $param`, a `$r := …` in a closure or a `whenever` block failed
on its second run with "Cannot assign to a readonly variable or a value". A
`:=` replaces the binding, whatever the variable was bound to (#24345).
