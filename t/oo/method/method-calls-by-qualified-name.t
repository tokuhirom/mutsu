use v6;
use lib $?FILE.IO.parent(4).add('t/lib').Str, $?FILE.IO.parent(3).add('lib').Str;
use Test;
use QualifiedCallShapes;

# Calls of a module's routines from methods that are called often enough to
# run as specialized bodies: by the qualified name and by the imported one.

plan 24;

class C {
    has $.seen is rw = 0;
    has @.list;
    method only($x) { QualifiedCallShapes::only($x) }
    method first-of(@a, @b) { QualifiedCallShapes::first-of(@a, @b) }
    method one(@a, @b) { QualifiedCallShapes::one(@a, @b) }
    method one-i(@a, @b) { one(@a, @b) }
    method one-try(@a, @b) { try { return QualifiedCallShapes::one(@a, @b) }; "after" }
    method two($x) { QualifiedCallShapes::two($x) }
    method two-i($x) { two($x) }
    method bump() { my $v = 1; QualifiedCallShapes::bump($v); QualifiedCallShapes::bump($v); $v }
    method bump-i() { my $v = 1; bump($v); bump($v); $v }
    method raw() { my $v = 1; QualifiedCallShapes::named-raw($v, 4); $v }
    method raw-i() { my $v = 1; named-raw($v, 4); $v }
    method counted($x) { QualifiedCallShapes::counted($x) ~ counted($x) }
    method narrow($x) { QualifiedCallShapes::narrow($x) ~ "|" ~ narrow($x) }
    method pushes($v) { my @a = 1, 2; QualifiedCallShapes::pushes(@a, $v); pushes(@a, $v); @a.join(',') }
    method attr($v) { QualifiedCallShapes::pushes(@!list, $v) }
    method dies($x) { my $r = "none"; try { $r = QualifiedCallShapes::dies($x) }; $! ?? "$r {$!.message}" !! $r }
    method dies-i($x) { my $r = "none"; try { $r = dies($x) }; $! ?? "$r {$!.message}" !! $r }
    method opt($x) { QualifiedCallShapes::opt($x) ~ "|" ~ opt($x, 1) ~ "|" ~ QualifiedCallShapes::opt($x, :n(3)) }
    method back($x) { $!seen = $x; QualifiedCallShapes::looks-back(self) + looks-back(self) }
    method wrapped($x) { QualifiedCallShapes::wrapped-later($x) }
    method cond($x) { QualifiedCallShapes::cond($x) ~ cond($x) }
}

my $c = C.new;
my @p = 7, 8;
my @q = 3, 4;

# The distinct answers of 400 calls, in the order they first came.
sub answers(&call) { (^400).map(&call).unique.join(' / ') }

is answers({ $c.only(4) }), '5', 'an only sub by its qualified name';
is answers({ $c.first-of(@p, @q) }), '4', 'array parameters';
is answers({ $c.one(@p, @q) }), '74', 'a multi with one candidate';
is answers({ $c.one-i(@p, @q) }), '74', 'the same, imported';
is answers({ $c.one-try(@p, @q) }), '74', 'returned from a try';
is answers({ $c.two($_ %% 2 ?? 3 !! 'x') }), 'int 3 / str x', 'two candidates, by the type of the argument';
is answers({ $c.two-i($_ %% 2 ?? 3 !! 'x') }), 'int 3 / str x', 'the same, imported';
is answers({ $c.bump }), '3', 'an is rw candidate changes the variable of the caller';
is answers({ $c.bump-i }), '3', 'the same, imported';
is answers({ $c.raw }), '5', 'a sigilless parameter of a candidate too';
is answers({ $c.raw-i }), '5', 'the same, imported';
is answers({ $c.counted(4) }), '<8><8>', 'a proto with a body of its own';
is answers({ $c.narrow(4) }), 'narrow wide 4|narrow wide 4', 'callsame goes on to the next candidate';
is answers({ $c.pushes(9) }), '1,2,9,9', 'the callee changes the array it was given';
$c.attr($_) for ^400;
is $c.list.elems, 400, 'and the array of an attribute';
is (^400).map({ $c.dies($_ + 1) }).grep(*.contains('no')).join(','),
    (50, 100 ... 400).map({ "none no $_" }).join(','), 'a candidate that dies';
is (^400).map({ $c.dies-i($_ + 1) }).grep(*.contains('no')).join(','),
    (50, 100 ... 400).map({ "none no $_" }).join(','), 'the same, imported';
is answers({ $c.opt(2) }), '2 5 7|2 1 7|2 5 3', 'optional and named parameters';
is (^400).map({ $c.back($_) }).sum, (^400).sum * 2, 'the callee sees what the method stored before the call';
is (^400).map({ $c.cond($_) }).Bag.sort.map({ .key ~ .value }).join(','), 'bigbig99,smallsmall301', 'a where clause';
is answers({ $c.wrapped(1) }), 'plain 1', 'before the routine is wrapped';
QualifiedCallShapes::wrap-it();
is answers({ $c.wrapped(1) }), 'wrapped plain 1', 'after it is';
is answers({ $c.two(any(3, 'x')).raku }), 'any("int 3", "str x")', 'a Junction threads';

# The name stays hidden where nothing brings it in.
throws-like { EVAL 'class D { method m { No::Such::Pkg::f(1) } }; D.new.m' }, Exception, 'an unknown package';
