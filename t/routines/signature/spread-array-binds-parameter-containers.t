use Test;

# `f(|@a)` passes the containers of the elements, so a parameter that binds a
# container writes the array, and one that binds a value does not (#23190).

plan 24;

sub rw($x is rw, $y)      { $x = 5 }
sub raw($x is raw, $y)    { $x = 5 }
sub bare(\x, $y)          { x = 5 }
sub copy($x is rw, $y is copy) { $y = 7; $y }
sub capture(|c)           { rw(|c) }
sub rest(\x, *@r)         { @r[0] = 9 }
sub named($x is rw, $y, :$k) { $x = $k }

for :&rw, :&raw, :&bare, :&capture {
    my @a = 1, 2;
    .value.(|@a);
    is-deeply @a, [5, 2], "{.key}: called through a variable";
}

my @a = 1, 2;
rw(|@a);
is-deeply @a, [5, 2], 'an `is rw` parameter';
@a = 1, 2;
raw(|@a);
is-deeply @a, [5, 2], 'an `is raw` parameter';
@a = 1, 2;
bare(|@a);
is-deeply @a, [5, 2], 'a sigilless parameter';
@a = 1, 2;
capture(|@a);
is-deeply @a, [5, 2], 'a capture that is passed on';
@a = 1, 2;
rest(|@a);
is-deeply @a, [1, 2], 'a slurpy after a sigilless parameter has its own containers';
@a = 1, 2;
named(|@a, k => @a.elems);
is-deeply @a, [2, 2], 'with a named argument that is evaluated later';

@a = 1, 2;
is copy(|@a), 7, 'an `is copy` parameter is writable';
is-deeply @a, [1, 2], 'and is no element of the array';
is copy(|@a[0, 1]), 7, 'the same for a slice';
is-deeply @a, [1, 2], 'which is not written either';

my $held = [1, 2];
rw(|$held);
is-deeply $held, $[5, 2], 'an array in a scalar';
my @nested = [1, 2],;
rw(|@nested[0]);
is-deeply @nested, [[5, 2],], 'an array in an array';
lives-ok { rw(|[1, 2]) }, 'an array nobody holds';
dies-ok { rw(|(1, 2)) }, 'a List holds no containers';

class C {
    has @.items;
    method set($x is rw, $y)          { $x = 5 }
    method copy($x is rw, $y is copy) { $y = 7 }
    method own                        { self.set(|@!items) }
}
@a = 1, 2;
C.set(|@a);
is-deeply @a, [5, 2], 'a method';
@a = 1, 2;
C.copy(|@a);
is-deeply @a, [1, 2], 'an `is copy` parameter of a method';
my $c = C.new(items => [1, 2]);
$c.own;
is-deeply $c.items, [5, 2], 'an attribute';

multi pick(Int $x is rw, Str $y) { $x = 5 }
multi pick(Str $x is rw, $y)     { $x = 'z' }
@a = 'a', 2;
pick(|@a);
is-deeply @a, ['z', 2], 'the candidate a multi picks';

@a = 1, 2;
$_++ for slip(@a);
is-deeply @a, [2, 3], '`for slip(@a)`';
@a = 1, 2;
for slip(@a), 3 { $_++ if $_ < 3 }
is-deeply @a, [2, 3], '`slip(@a)` among other items';
