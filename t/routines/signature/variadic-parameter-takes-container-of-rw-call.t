use Test;

# Which arguments a `*@x` receives in a container (#23158): the result of an
# `is rw` accessor comes in one, that of any other method, a loop's term bound
# to a value and a constant do not.

plan 42;

sub w(*@x) { @x.map({ .VAR.^name }).join(' ') }
sub at0(*@x) { @x[0].VAR.^name }

class C {
    has $.ro = 1;
    has $.rw is rw = 1;
    has $!own = 1;
    has @.list = 1, 2;
    method m { 3 }
    method handed is rw { $!own }
    method take(*@x) { @x[0].VAR.^name }
    method inside { at0(self.ro), at0($.ro), at0(self.rw), at0($.rw) }
}
my $c = C.new;

is at0($c.ro), 'Int', 'a readonly accessor';
is at0($c.rw), 'Scalar', 'an is rw accessor';
is at0($c.m), 'Int', 'a method';
is at0($c.handed), 'Scalar', 'an is rw method';
is at0(1, $c.ro), 'Int', 'beside a literal';
is at0(1, $c.rw), 'Scalar', 'a container among the arguments gives every element one';
is-deeply C.new.inside, ('Int', 'Scalar', 'Scalar', 'Scalar'), 'the accessors of self; $.ro is itemized';

is $c.take($c.ro), 'Int', 'a method takes a readonly accessor';
is $c.take($c.rw), 'Scalar', 'a method takes an is rw accessor';
{
    my $name = 'take';
    is $c."$name"($c.rw), 'Scalar', 'a method called by name';
    my $f = &at0;
    is $f($c.ro), 'Int', 'a code value takes a readonly accessor';
    is $f($c.rw), 'Scalar', 'a code value takes an is rw accessor';
    is &at0($c.rw), 'Scalar', '&at0(...)';
    my $block = -> *@x { @x[0].VAR.^name };
    is $block($c.ro), 'Int', 'a pointy block takes a readonly accessor';
    is $block($c.rw), 'Scalar', 'a pointy block takes an is rw accessor';
}
{
    sub later($first, *@x) { @x[0].VAR.^name }
    is later(1, $c.ro), 'Int', 'a slurpy after a parameter';
    is later(1, $c.rw), 'Scalar', '... of an is rw accessor';
    is later(1, 2, $c.rw), 'Scalar', '... as its second element';
}

is at0(|(1, 2), $c.ro), 'Int', 'after a slip of literals';
is at0(|(1, 2), $c.rw), 'Scalar', 'an is rw accessor after a slip';
is at0($c.rw, |(1, 2)), 'Scalar', 'an is rw accessor before a slip';
is at0(|(), 1), 'Int', 'a slip of nothing';
{
    sub second($a, $x is rw) { $x = 8 }
    my $d = C.new;
    second(|(1,), $d.rw);
    is $d.rw, 8, 'an is rw parameter takes the accessor after a slip';
    $d.rw = 2;
    my $s = &second;
    $s(|(1,), $d.rw);
    is $d.rw, 8, '... of a code value';
    sub named($x is rw, :$b) { $x = 9 }
    named(:b, $d.rw);
    is $d.rw, 9, 'and after a named argument';
}

{
    my @a = 3, 1, 2;
    is at0(@a.max), 'Int', '.max';
    is at0(@a.min), 'Int', '.min';
    is at0(@a.sum), 'Int', '.sum';
    is at0(@a.elems), 'Int', '.elems';
    is at0(@a.head), 'Scalar', '.head of an Array is its element';
    is at0(@a.first), 'Scalar', '.first of an Array is its element';
    is at0("ab".Bool), 'Bool', '.Bool';
    is at0(@a.pop), 'Int', '.pop';
}

{
    my @seen;
    for 1, 2 -> \y { @seen.push: at0(y) }
    is @seen.join(' '), 'Int Int', 'the term of a loop over values';
    my @a = 1, 2;
    @seen = ();
    for @a -> \y { @seen.push: at0(y) }
    is @seen.join(' '), 'Scalar Scalar', 'the term of a loop over an Array';
    constant T = Int;
    is at0(T), 'Int', 'a constant that is a type object';
}

{
    sub write(*@x) { @x[0] = 7; @x }
    throws-like { write($c.ro) }, Exception, 'the value of a readonly accessor cannot be written';
    throws-like { write($c.m) }, Exception, 'nor the result of a method';
    is-deeply write($c.rw), [7], 'the element of an is rw accessor can';
    is $c.rw, 1, '... and the attribute keeps its value';
    is-deeply write($c.list), [7, 2], 'the elements of a list attribute can';
    is-deeply $c.list, [1, 2], '... and the attribute keeps its value';
}
