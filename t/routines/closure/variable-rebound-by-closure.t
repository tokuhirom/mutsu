use Test;

# A variable that a closure binds to another one is that variable for
# everything that takes it afterwards.

plan 13;

{ my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); { temp $q = 5; is $x, 5, 'temp stores into the bound variable'; }; is "$x $q", '1 1', '... and restores it'; }
{ my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); sub s(*@p is raw) { @p[0] = 5 }; s($q); is "$x $q", '5 5', '*@p is raw'; }
{ my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); sub s(**@p is raw) { @p[0] = 5 }; s($q); is "$x $q", '5 5', '**@p is raw'; }
{ my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); sub s(+@p is raw) { @p[0] = 5 }; s($q); is "$x $q", '5 5', '+@p is raw'; }
{ my @a = 1, 2; my $q = 0; my $f = { $q := @a[0] }; $f(); sub s(**@p is raw) { @p[0] = 5 }; s($q); is "@a[] $q", '5 2 5', 'bound to an element'; }
{ my class A { method t(*@p is raw) { @p[0]++ } }; my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); A.t($q); is "$x $q", '2 2', 'the slurpy of a method'; }
{ my $x = 1; my $q = 0; my $f = { $q := $x }; $f(); sub s(|c) { c[0]++ }; s($q); is "$x $q", '2 2', 'a capture parameter'; }
{
    my $x = 1; my $q = 0; my $f = { $q := $x }; $f();
    my \r = $q; $q := 5; r = 8;
    is "$x $q {r}", '8 5 8', 'a term keeps the container the variable had';
}
{
    my $x = 1; my $y = 2; my $q = 0; my $f = -> \v { $q := v };
    $f($x); my \k = $q; $f($y); $q = 6; k = 9;
    is "$x $y $q", '9 6 6', '... when the closure binds the variable again';
}

{ my $e; { $e{1;2} = 7 }(); is $e.raku, '${"1" => ${"2" => 7}}', 'a hash made in a captured variable is one item'; }
{ my $e; sub f { $e{1;2} = 7 }; f; my @a = $e; is @a.elems, 1, '... in an array'; is @a[0].^name, 'Hash', '... as it is'; }
