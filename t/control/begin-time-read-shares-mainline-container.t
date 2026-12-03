use Test;

# A BEGIN-time or registration-time read of a unit-mainline scalar shares the
# container its declaration fills at run time, as rakudo's static lexpad does
# (ADR-19885, #19885). Routine frames keep a fresh container per run. Every
# expected value was checked against rakudo.

plan 15;

my $u = 1; my @l = BEGIN { [\($u)] }; $u = 5;
is @l[0][0], 5, 'a BEGIN capture of a mainline scalar sees later assignments';

{
    my $b = 1; my @lb = BEGIN { [\($b)] }; $b = 5;
    is @lb[0][0], Any, 'a block\'s own scalar gets a fresh container on its run';
}

my $x = 1; my $r := BEGIN { $x }; $x = 9;
is $r, 9, 'my $r := BEGIN { $x } binds $x\'s container';

my $q; my $qq := BEGIN { $q }; $q = 7;
is $qq, 7, 'an uninitialized declaration shares its container too';

my Int $t = 3; my $rt := BEGIN { $t }; $t = 8;
is $rt, 8, 'a typed declaration shares its container';
throws-like { $rt = 'x' }, X::TypeCheck::Assignment, 'and keeps its type constraint';

my $y = 1; my $ry; $ry := BEGIN { $y }; $y = 6;
is $ry, 6, 'a bind statement to a BEGIN value shares the container';

my @a = 1; my $ra = BEGIN { @a }; @a.push(2);
is-deeply $ra, [1, 2], 'an array shares its container, as before';

my $w = 5; BEGIN { $w = 10 };
is $w, 5, 'a BEGIN assignment is replaced by the run-time initializer';

sub f { my $z = 1; my $c = BEGIN { \($z) }; $z = 2; $c[0] }
is f(), Any, 'a routine local keeps a fresh container per run';

is EVAL(q[my $e = 1; my $l := BEGIN { $e }; $e = 6; $l]), 6,
    'an EVAL\'d unit\'s mainline shares its containers';

my $d is default(42); my $rd := BEGIN { $d }; $d = Nil;
is $rd, 42, 'the declared default still applies through the shared container';

my $n = 1; my $cn = BEGIN { -> { $n } }; $n = 7;
is $cn(), 7, 'a BEGIN closure reads the shared container';

my @kept;
multi trait_mod:<is>(Routine $, :$probe!) { @kept.push: $probe }
my $v = 3;
sub g() is probe(("x", $v)) { }
is-deeply @kept[0].List, ("x", 3), 'a trait argument list holds the scalar\'s container';
$v = 4;
is-deeply @kept[0].List, ("x", 4), 'and sees later assignments';
