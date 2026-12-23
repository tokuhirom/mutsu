use Test;

# An element of a `$` variable that still holds nothing, bound or passed
# writable inside a closure or a routine that captured the variable, creates
# its container in that variable on the first write. #23307

plan 14;

{ my $s; my $c = { my $r := $s<a>; $r = 1 }; $c(); is-deeply $s, ${ a => 1 }, 'a bind in a closure' }
{ my $s; my $c = { my $r := $s[0]; $r = 1 }; $c(); is-deeply $s, $[1], 'a positional bind' }
{ my $s; my $c = { my $r := $s<a><b>; $r = 1 }; $c(); is $s<a><b>, 1, 'a bind two levels down' }
{ my $s; my $c = { my $r := $s<a>; 1 }; $c(); nok $s.defined, 'a bind alone creates nothing' }
{ my $s; my $c = { without $s<a> { $_ = 1 } }; $c(); is-deeply $s, ${ a => 1 }, 'without' }
{ my $s; my $c = { given $s<a> { $_ = 1 } }; $c(); is-deeply $s, ${ a => 1 }, 'given' }
{ my $s; my $c = { $_ = 1 for $s<a> }; $c(); is-deeply $s, ${ a => 1 }, 'for' }
{
    my $s;
    my $c = { sub g($x is rw) { $x = 1 }; g($s<a>) };
    $c();
    is-deeply $s, ${ a => 1 }, 'an `is rw` argument';
}
{
    my $s;
    sub store { my $r := $s<a>; $r = 1 }
    store;
    is-deeply $s, ${ a => 1 }, 'a named sub';
}
{
    my $s;
    sub show($x) { $x.defined }
    my $c = { show($s<a>) };
    nok $c(), 'a read-only argument is undefined';
    nok $s.defined, '... and creates nothing';
    $s = { a => 5 };
    ok $c(), '... and the same closure sees a later value';
}
{
    # The same reads of a variable that holds a value.
    my $h = { a => 1 };
    my $sum = 0;
    sub same($x) { $x }
    sub total { $sum += same($h<a>) for ^50; $sum }
    is total, 50, 'an element argument of a captured hash';
    is (^5).map({ same($h<a>) + $_ }).sum, 15, '... in a map block';
}
