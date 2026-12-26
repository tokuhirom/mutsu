use Test;

# `&return` called as a value leaves the running routine, whether or not a
# `return` is written in it (docs/rakudo-divergences.md C8, #24638).

plan 5;

sub written { &return(5); return 0 }
is written(), 5, 'in a routine with a `return`';

# rakudo: "Attempt to return outside of any Routine"
sub unwritten { &return(5); 0 }
is unwritten(), 5, 'in a routine without one';

sub variable { my &r = &return; r(5); 0 }
is variable(), 5, 'through a variable';

sub rw { &return-rw(5); 0 }
is rw(), 5, '&return-rw';

sub method-form { 5.&return; 0 }
is method-form(), 5, 'as a method';
