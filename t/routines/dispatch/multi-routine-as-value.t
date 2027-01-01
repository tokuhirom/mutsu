use Test;

# `&p` of a `multi` family, read again and again: a later read may answer the
# dispatcher an earlier one built, so every shape is read more than once.
plan 41;

proto p(|) {*}
multi p(Int $x) { "i$x" }
multi p(Str $x) { "s$x" }

for 1, 2 {
    is (1, 'b').map(&p).join(','), 'i1,sb', "map(&p), read $_";
    my $f = &p;
    is $f('a'), 'sa', "called through a variable, read $_";
    is &p.candidates.elems, 2, "candidates, read $_";
}
ok &p === &p, 'two reads are the same routine';

# A candidate that reads or writes an outer variable.
my $outer = 1;
multi adds(Int $x) { $outer += $x }
multi adds(Str $x) { $outer }
for 1, 2 {
    my &f = &adds;
    f(3);
    is f(''), 1 + 3 * $_, "a candidate that writes an outer variable, read $_";
}

my $limit = 3;
multi lim(Int $x where { $x > $limit }) { 'over' }
multi lim(Int $x, :$k = $limit) { "under$k" }
for 3, 10 {
    $limit = $_;
    my &f = &lim;
    is f(5), ($_ == 3 ?? 'over' !! 'under10'), "where and default see the outer variable at $_";
}

# Another candidate in an inner scope, gone after it.
{
    multi p(Rat $x) { "r$x" }
    for 1, 2 {
        my &f = &p;
        is f(1.5), 'r1.5', "a candidate of the inner scope, read $_";
        is f(1), 'i1', "one of the outer scope, read $_";
    }
}
is &p.candidates.elems, 2, 'the inner candidate is gone';

# A family of a routine closes over the run that read it.
sub outer($t) {
    multi inn(Int $x) { $t + $x }
    multi inn(Str $x) { $t }
    &inn
}
outer(1);
my $two = outer(2);
is $two(10), 12, 'a later run has its own variable';

# A proto that does more than dispatch.
proto wrapped($x) { '[' ~ {*} ~ ']' }
multi wrapped(Int $x) { $x }
multi wrapped(Str $x) { "'$x'" }
for 1, 2 {
    my &f = &wrapped;
    is f(1), '[1]', "the proto's body runs, read $_";
    is &wrapped.signature.gist, '($x)', "the proto's signature, read $_";
}

multi pick($x) { 'first' }
multi pick($y) is default { 'default' }
for 1, 2 {
    my &f = &pick;
    is f(1), 'default', "is default, read $_";
}

multi down(Int $x) { 'int ' ~ callsame }
multi down(Any $x) { "any $x" }
multi again(Int $x) { $x > 2 ?? 'big' !! samewith($x + 1) }
multi again(Str $x) { samewith($x.Int) }
for 1, 2 {
    my &f = &down;
    is f(3), 'int any 3', "callsame, read $_";
    my &g = &again;
    is g('0'), 'big', "samewith, read $_";
}

multi count(Int $x) { state $n = 0; ++$n }
multi count(Str $x) { state $n = 100; ++$n }
for 1, 2 {
    my &f = &count;
    is f(1), $_, "a state variable goes on, read $_";
}
is count(1), 3, 'and by name';

for 1, 2 -> $i {
    my $*D = $i;
    multi dyn(Int $x) { $*D }
    multi dyn(Str $x) { $x }
    my &f = &dyn;
    is f(1), $i, "a dynamic variable of the caller, read $i";
}

my $handle = &p.wrap(-> |c { '<' ~ callsame() ~ '>' });
my $w = &p;
is $w(1), '<i1>', 'a wrap made after a read';
&p.unwrap($handle);
$w = &p;
is $w(1), 'i1', 'and undone';

multi infix:<+++>(Int $a, Int $b) { $a * 10 + $b }
multi infix:<+++>(Str $a, Str $b) { "$a+$b" }
for 1, 2 {
    is [1, 2, 3].reduce(&infix:<+++>), 123, "an operator family, read $_";
}

class C { method m { my &f = &p; f(5) } }
is C.new.m ~ C.new.m, 'i5i5', 'read in a method';

is await((^4).map({ start { my &f = &p; f($_) } })).join(','), 'i0,i1,i2,i3', 'read in threads';

proto late(|) {*}
for 1, 2 { my $f = &late; is $f.candidates.elems, 0, "a proto without candidates, read $_" }
&late.add_dispatchee(sub (Str $) { 's' });
is &late.candidates.elems, 1, 'and one added later';
