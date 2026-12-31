use Test;

# A callee that binds, stores or lends a variable of its own never changes a
# variable of the caller that has the same name and was declared with `:=`.

plan 18;

sub binder { my $z = 1; sub { my $w := $z; $w + 1 } }
my &F = binder();

sub from-parameter($p) { my $z := $p; F(); $z }
is from-parameter(9), 9, 'bound to a parameter';
is from-parameter(8), 8, '... again, with the same callee';

sub from-variable($p) { my $q = $p; my $z := $q; F(); $z }
is from-variable(9), 9, 'bound to a variable';

sub from-value { my $z := 9; F(); $z }
is from-value(), 9, 'bound to a value';

class C { method m($p) { my $z := $p; F(); $z } }
is C.m(9), 9, 'in a method';

sub twice($p) { my $z := $p; my $a = F(); my $b = $z; F(); "$a $b $z" }
is twice(9), '2 9 9', 'read between two calls';

sub each(\x, &c) { c(x) }
sub lender { my $x = 1; sub { each($x, { $_ + 1 }) } }
my &L = lender();
sub beside-lender($p) { my $x := $p; my $r = L(); "$r $x" }
is beside-lender(9), '2 9', 'a callee that hands its variable to a raw parameter';

module M {
    my $z = 1;
    our sub nested    { $z = do { my $z = 3; $z + 1 }; $z }
    our sub chosen    { (1 ?? $z !! $z) = 5; $z }
    our sub temporary { temp $z = 6; $z }
}
for (nested => 4, chosen => 5, temporary => 6) -> (:key($name), :value($expected)) {
    my &code = M::{'&' ~ $name};
    sub beside-module($p) { my $z := $p; my $r = code(); "$r $z" }
    is beside-module(9), "$expected 9", "a module's variable: $name";
}

# What a callee is given is still changed through the binding.
sub store($x is rw) { $x = 5 }
sub lent($p is copy) { my $z := $p; store($z); "$z $p" }
is lent(1), '5 5', 'an `is rw` argument';

sub replaced($p is copy) { my $z := $p; substr-rw($z, 0, 1) = 'X'; "$z $p" }
is replaced('abc'), 'Xbc Xbc', 'substr-rw';

sub substituted($p is copy) { my $z := $p; $z ~~ s/a/Q/; "$z $p" }
is substituted('abc'), 'Qbc Qbc', 'a substitution';

sub F2 { $CALLER::z = 7 }
sub dynamic { my $q is dynamic = 3; my $z is dynamic := $q; F2(); $z }
is dynamic(), 7, '$CALLER::';

# A caller further out with a variable of that name keeps its own too.
{
    my &code = M::{'&temporary'};
    sub inner($p) { my $q = $p; my $z; $z := $q; my $r = code(); "$r $z" }
    sub outer { my $z = 50; my $r = inner(9); "$r $z" }
    is outer(), '6 9 50', "two callers, call $_" for 1..3;
    sub outer-bound { my $z := 50; my $r = inner(9); "$r $z" }
    outer-bound();
    is outer-bound(), '6 9 50', 'two callers, both bound';
}
