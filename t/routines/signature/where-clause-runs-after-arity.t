use Test;

# How often, and when, a `where` clause runs (#23833, #23873).

plan 24;

my @ran;
sub ran($name, $answer = True) { @ran.push($name); $answer }
sub runs(&call, @expected, $why) {
    @ran = ();
    try call();
    is-deeply @ran.List, @expected.List, $why;
}

# The number of positionals is checked before any clause runs.
sub two($a where { ran 'a' }, $b) { }
runs { two(|(1,)) },       (), 'too few arguments';
runs { two(|(1, 2, 3)) },  (), 'too many arguments';
runs { two(1, 2) },        ('a',), 'the right number';
sub slurps($a where { ran 'a' }, *@rest) { }
runs { slurps(|()) },      (), 'too few before a slurpy';
sub unnamed($a where { ran 'a' }, $) { }
runs { unnamed(|(1,)) },   (), 'a missing anonymous parameter';
my &block = -> $a where { ran 'a' }, $b { };
runs { block(1) },         (), 'a pointy block';
class C { method m($a where { ran 'a' }, $b) { } }
runs { C.m(|(1,)) },       (), 'a method';
sub typed(Int $a, $b) { }
throws-like { typed(|('s',)) }, X::AdHoc, message => /'Too few positionals'/,
    'the count is reported rather than a type';

# A call that no candidate takes asks each candidate once.
multi nobody(Int $a where { ran 'i', False }) { }
multi nobody(Any $a where { ran 'any', False }) { }
multi nobody(Str $a) { }
runs { nobody(5) },          ('i', 'any'), 'multi sub';
runs { nobody(5) },          ('i', 'any'), 'multi sub, second call';
throws-like { nobody(5) }, X::Multi::NoMatch, 'and it is a NoMatch';
runs { &nobody(5) },         ('i', 'any'), 'through its code object';
proto starred(|) {*}
multi starred(Int $a where { ran 'i', False }) { }
runs { starred(5) },       ('i',), 'under a proto';
throws-like { starred(5) }, X::Multi::NoMatch, 'a NoMatch under a proto too';
class D {
    multi method m(Int $a where { ran 'i', False }) { }
    multi method m(Str $a) { }
    proto method p(|) {*}
    multi method p(Int $a where { ran 'i', False }) { }
}
runs { D.m(5) },           ('i',), 'multi method on a type object';
runs { D.new.m(5) },       ('i',), 'multi method on an instance';
throws-like { D.new.m(5) }, X::Multi::NoMatch, 'a NoMatch';
runs { D.new.p(5) },       ('i',), 'under a proto method';

# A call that a candidate takes.
multi some(Int $a where { ran 'first', False }) { }
multi some(Int $a where { ran 'second' }) { }
runs { some(5) },          ('first', 'second'), 'stops at the candidate that binds';
class E { multi method map(Int $a where { ran 'i', False }) { } }
is E.new.map({ 7 }).List, (7,), 'a built-in method of the name still answers';

# A defaulted parameter, called from a `.map` block.
sub defaulted($a where { ran 'a' } = 5) { $a }
runs { (^2).map({ defaulted() }).eager }, ('a', 'a'), 'a positional default in .map';
sub named(:$a where { ran 'a' } = 5) { $a }
runs { (^2).map({ named() }).eager },     ('a', 'a'), 'a named default in .map';
sub both($a, $b = $a, $c where { ran($c // 'undefined', $c == $b) } = $b) { "$a$b$c" }
is (^2).map({ both(1) }).join, '111111', 'a clause that reads another parameter';
runs { (^2).map({ both(1) }).eager },     (1, 1), 'and runs with it bound';
