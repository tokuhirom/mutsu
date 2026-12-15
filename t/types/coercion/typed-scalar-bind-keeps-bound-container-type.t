use Test;

# `my Str $x := <container>` checks the bound value against `Str` once. The
# name then holds the bound container, and a later store is checked against
# that container's own constraint, not the declared type (#22306). Expected
# values from rakudo 2026.11.
plan 7;

my @a = "x", "y";
my $i = 0;
my Str $x := @a[$i];
$x = 5;
is-deeply @a, [5, "y"], 'a store goes into the bound element unchecked by Str';

my $s = "a";
my Str $y := $s;
$y = 5;
is $s, 5, 'the same for a bound untyped scalar';

sub f() { my Str $q := @a[1]; $q = 7 }
f();
is-deeply @a, [5, 7], 'and inside a routine';

my @b = "z";
my Str $v := @b[0];
is $v.VAR.of.^name, 'Mu', 'the name reports the bound container';

my Int $n;
my Int $m := $n;
throws-like { $m = "s" }, X::TypeCheck::Assignment,
    'the bound container keeps its own constraint';

throws-like { my Str $w := 5 }, X::TypeCheck::Binding,
    'the bound value is still checked against the declared type';

my Int $k := 3;
dies-ok { $k = 4 }, 'a bound value is not assignable';
