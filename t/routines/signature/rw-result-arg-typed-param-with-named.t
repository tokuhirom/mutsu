use Test;

plan 4;

# An `is rw` routine's result is its container; a typed positional of a
# routine that also takes a named parameter binds its value (#22826).
my $s = "p";
sub rs() is rw { $s }
sub takes-str(Str $x, :$opt) { $x }
is takes-str(rs()), "p", 'rw result binds a Str positional beside a named param';
is takes-str(rs(), :opt(1)), "p", 'same with the named argument passed';

my $n = 5;
sub rn() is rw { $n }
sub takes-int(Int $x, :$opt) { $x + 1 }
is takes-int(rn()), 6, 'rw result binds an Int positional beside a named param';
throws-like { takes-int(rs()) }, X::TypeCheck::Binding::Parameter,
    'a wrong type still fails the binding';
