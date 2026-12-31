use Test;

# A list item is the variable in scope, not what a same-named variable of an
# inner block was bound to.

plan 18;

{ my $e = 9; for ^2 { my $k = 1; my $e := $k; }; is-deeply ($e, 2), (9, 2), 'after a loop'; }
{ my $e = 9; if 1 { my $k = 1; my $e := $k; }; is-deeply ($e, 2), (9, 2), 'after an if'; }
{ my $e = 9; for ^2 { my $k = 1; my $e := $k; }; my @l := ($e, 2); @l[0] = 3; is $e, 3, 'the item is the container'; }
{
    my $e = 9; my $k = 2;
    for ^1 { my $e := $k; my @l := ($e, 4); @l[0] = 7; is $k, 7, 'inside the loop the item is the bound variable'; }
    is-deeply ($e, 2), (9, 2), '... and after it the outer one';
}
{
    my $e = 9; my $k = 2;
    for ^1 { my $e := $k; my $p = (a => $e); $p.value = 5; is $k, 5, 'the value of a Pair'; }
    my $p = (a => $e); $p.value = 6; is "$e $k", '6 5', '... after the loop';
}
{
    my $e = 9; my $k = 2;
    for ^2 { my $e := $k; my $c = \($e); $c[0]++; }
    my $c = \($e); $c[0]++;
    is "$e $k", '10 4', 'the argument of a Capture';
}
{ sub f($k is rw) { my $e = 9; for ^1 { my $e := $k; my @l := ($e, 1); @l[0]++ }; ($e, 2) }; my $z = 3; is-deeply f($z), (9, 2), 'in a sub'; is $z, 4, '... that writes its parameter'; }

{ my $x = 1; for $x, my $ { $_++ }; is $x, 2, 'an anonymous variable as a loop item'; }
{ my $x = 1; $_++ for $x, my $; is $x, 2, '... of a statement modifier'; }

# `:=` binds the outer variable, too, after a loop bound one of the same name.
{ my $k = 1; my $e = 9; for ^2 { my $e := $k }; my $g := $e; $g = 3; is "$g $e $k", '3 3 1', 'a bind after a loop'; }
{ my $f = { my $k = 1; my $e = 9; for ^2 { my $e := $k; $e++ }; my $g := $e; $g = 3; "$g $e $k" }; is $f(), '3 3 3', '... in a closure'; }
{ my $k = 1; my $e = 9; if 1 { my $e := $k; $e++ }; my $g := $e; $g++; is "$g $e $k", '10 10 2', '... after an if'; }
{ my $k = 1; my $e = 9; my $q = 5; for ^2 { my $e := $k }; $q := $e; $q = 3; is "$q $e $k", '3 3 1', '... of a variable that exists'; }
{ my $k = 1; my $e = 9; for ^2 { my $e := $k }; my \g = $e; g = 3; is "{g} $e $k", '3 3 1', '... of a sigilless name'; }
{ my $k = 1; my $e = 9; for ^1 { my $e := $k; my $g := $e; $g = 3 }; is "$e $k", '9 3', 'a bind inside the loop goes to the inner one'; }
