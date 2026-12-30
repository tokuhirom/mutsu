use Test;

plan 52;

# A method call that names a variable (`:$v`, `a => $v`) hands its callee the
# variable's container. A repeated call of a method that only reads its
# parameters takes the values instead; every other callee must still get the
# container. Each call below runs several times at one site.

my $outer = 3;
my $text = 'x';

class Reader {
    has $.n = 10;
    method named(:$a) { $a }
    method two(:$a, :$b) { "$a/$b" }
    method typed(Int :$a!) { $a + 1 }
    method copied(:$a is copy) { $a++; $a }
    method defaulted(:$a = 5, :$b = 6) { "$a,$b" }
    method mixed($p, :$a) { $p ~ $a }
    method array(:@a) { @a.push(9); @a.elems }
    method list(:$a) { $a.push(8); $a.elems }
    method calls(:$a, :&f) { f(); $a }
    method keeps(:$a) { sub { $a } }
    method kind(:$a) { $a.^name }
    method renamed(:key($a)) { $a }
    method plus(:$a) { $a + $!n }
    method assigns(:$a) { $a = 1 }
}

class Writer {
    method rw(:$a! is rw) { $a++ }
    method raw(:$a is raw) { $a++ }
    method capture(|c) { c<a>++ }
    method slurpy(*%h) { %h<a>++ }
    method rest() { %_<a>++ }
    method extra(:$b) { %_<a>++ }
}

class Base {
    method up(:$a! is rw) { $a++; 'base' }
}
class Derived is Base {
    method up(:$a) { callsame }
}

my $r = Reader.new;
my $w = Writer.new;

# The variable of the calling frame.
sub own() {
    my $v = 1;
    my @got;
    for ^4 { @got.push: $r.named(a => $v); $v++ }
    @got.join(' ');
}
is own(), '1 2 3 4', 'each call sees the value of its time';
is own(), '1 2 3 4', '... and so in the next activation';

# A variable of an enclosing scope.
sub outside() { $r.named(a => $outer) }
is (^4).map({ $outer = $_; outside() }).join(' '), '0 1 2 3', 'an outer variable, as it changes';
sub outside-colon() { $r.named(:a($outer)) }
is (^4).map({ $outer = $_; outside-colon() }).join(' '), '0 1 2 3', 'the colon form';
sub outside-two() { $r.two(a => $outer, b => $text) }
is (^3).map({ $outer = $_; outside-two() }).join(' '), '0/x 1/x 2/x', 'two outer variables';

# An argument after it that writes the variable.
$outer = 1;
sub written-later() { $r.two(a => $outer, b => ($outer = $outer + 1)) }
is (^3).map({ written-later() }).join(' '), '2/2 3/3 4/4', 'a later argument writes the outer variable';
sub written-later-own() { my $v = 1; $r.two(a => $v, b => ($v = 7)) }
is (^3).map({ written-later-own() }).join(' '), '7/7 7/7 7/7', 'a later argument writes the own variable';
sub bump() { ++$outer }
$outer = 1;
sub written-by-call() { $r.two(a => $outer, b => bump()) }
is (^3).map({ written-by-call() }).join(' '), '2/2 3/3 4/4', 'a later call writes the outer variable';

# The callee's own ways with its parameter.
sub typed($n) { my $v = $n; $r.typed(a => $v) }
is (^3).map({ typed($_) }).join(' '), '1 2 3', 'a typed parameter';
throws-like { typed('no') }, Exception, 'a value of another type is refused';
is typed(5), 6, '... and the site goes on';
sub copied() { my $v = 3; my $got = $r.copied(a => $v); "$got $v" }
is (^3).map({ copied() }).join(','), '4 3,4 3,4 3', '`is copy` leaves the variable alone';
sub defaulted() { my $v = 1; $r.defaulted(b => $v) }
is (^3).map({ defaulted() }).join(' '), '5,1 5,1 5,1', 'a default beside it';
sub mixed() { my $v = 1; $r.mixed('p', a => $v) }
is (^3).map({ mixed() }).join(' '), 'p1 p1 p1', 'a positional beside it';
sub renamed() { my $v = 4; $r.renamed(key => $v) }
is (^3).map({ renamed() }).join(' '), '4 4 4', 'a renamed parameter';
sub plus() { my $v = 4; $r.plus(a => $v) }
is (^3).map({ plus() }).join(' '), '14 14 14', 'an attribute beside it';
sub assigns() { my $v = 4; try $r.assigns(a => $v); $v }
is (^3).map({ assigns() }).join(' '), '4 4 4', 'a readonly parameter does not write';
throws-like { my $v = 4; $r.assigns(a => $v) }, Exception, '... but dies';

# Aggregates held in a Scalar are the same objects.
sub in-array() { my $v = [1, 2]; $r.array(a => $v); $v.elems }
is (^3).map({ in-array() }).join(' '), '3 3 3', 'an Array in a Scalar, bound to `:@a`';
sub list() { my $v = [1, 2]; $r.list(a => $v); $v.elems }
is (^3).map({ list() }).join(' '), '3 3 3', 'an Array in a Scalar, bound to `:$a`';
my $held = [];
sub outer-list() { $r.list(a => $held) }
is (^3).map({ outer-list() }).join(' '), '1 2 3', 'an outer Array in a Scalar';

# The values that need care.
sub kind($v) { my $x = $v; $r.kind(a => $x) }
is (1, 'a', 1.5, Int, Any, (1, 2), [1], {:1a}, True).map({ kind($_) }).join(' '),
    'Int Str Rat Int Any List Array Hash Bool', 'the type of each value';
sub unset() { my Int $x; $r.kind(a => $x) }
is (^3).map({ unset() }).join(' '), 'Int Int Int', 'an unset typed variable';
sub nil() { my $x = 5; $x = Nil; $r.kind(a => $x) }
is (^3).map({ nil() }).join(' '), 'Any Any Any', 'a variable set to Nil';

# A readonly parameter holds what it was given.
sub during() { my $v = 1; $r.calls(a => $v, f => { $v = 2 }) }
is (^3).map({ during() }).join(' '), '1 1 1', 'a write during the call is not seen';
sub during-outer() { $outer = 1; $r.calls(a => $outer, f => { $outer = 2 }) }
is (^3).map({ during-outer() }).join(' '), '1 1 1', '... nor one of an outer variable';
sub kept() { my $v = 1; my &k = $r.keeps(a => $v); $v = 2; k() }
is (^3).map({ kept() }).join(' '), '1 1 1', 'a closure over the parameter';

# The callees that write.
for <rw raw capture slurpy> -> $name {
    my &site = do given $name {
        when 'rw'      { sub { my $v = 1; $w.rw(a => $v); $v } }
        when 'raw'     { sub { my $v = 1; $w.raw(a => $v); $v } }
        when 'capture' { sub { my $v = 1; $w.capture(a => $v); $v } }
        when 'slurpy'  { sub { my $v = 1; $w.slurpy(a => $v); $v } }
    }
    is (^4).map({ site() }).join(' '), '2 2 2 2', "`$name` writes the own variable";
}
sub rest() { my $v = 1; $w.rest(a => $v); $v }
is (^4).map({ rest() }).join(' '), '2 2 2 2', 'so does `%_`';
sub extra() { my $v = 1; my $b = 2; $w.extra(a => $v, b => $b); "$v$b" }
is (^4).map({ extra() }).join(' '), '22 22 22 22', '... beside a named parameter';
$outer = 0;
sub rw-outer() { $w.rw(a => $outer) }
rw-outer() for ^4;
is $outer, 4, '`is rw` writes an outer variable';
sub raw-outer() { $w.raw(a => $outer) }
raw-outer() for ^4;
is $outer, 8, '`is raw` writes an outer variable';
sub slurpy-outer() { $w.slurpy(a => $outer) }
slurpy-outer() for ^4;
is $outer, 12, 'a `*%h` writes an outer variable';
sub redispatched() { my $v = 1; my $got = Derived.new.up(a => $v); "$got$v" }
is (^4).map({ redispatched() }).join(' '), 'base2 base2 base2 base2', 'the next candidate writes';

# One site, several classes: a reader and a writer.
class Same   { method go(:$a) { $a } }
class Change { method go(:$a! is rw) { $a++ } }
sub either($o) { my $v = 1; $o.go(a => $v); $v }
my $same = Same.new;
my $change = Change.new;
is ($same, $same, $change, $change, $same, $change).map({ either($_) }).join(' '),
    '1 1 2 2 1 2', 'a site that sees both';

# Bindings and other names.
sub bound() { my $v = 1; my $u := $v; $w.rw(a => $u); $r.named(a => $u) + $v }
is (^3).map({ bound() }).join(' '), '4 4 4', 'a name bound to another variable';
sub term() { my \t = 5; $r.named(a => t) }
is (^3).map({ term() }).join(' '), '5 5 5', 'a sigilless term';
sub param($p) { $r.named(a => $p) }
is (^3).map({ param($_) }).join(' '), '0 1 2', 'a readonly parameter of the caller';
sub topics() { (1, 2, 3).map({ $r.named(a => $_) }).join(' ') }
is (^2).map({ topics() }).join(' '), '1 2 3 1 2 3', 'the topic';
sub looped() { my $s = 0; for 1 .. 3 -> $i { $s += $r.named(a => $i) }; $s }
is (^2).map({ looped() }).join(' '), '6 6', 'a loop parameter';
sub proxied() {
    my $n = 0;
    my $p := Proxy.new(FETCH => { ++$n }, STORE => -> $, $v { $n = $v });
    $r.kind(a => $p);
}
is (^3).map({ proxied() }).join(' '), 'Int Int Int', 'a Proxy';
sub captured() { my $v = 1; my &inc = { $v++ }; inc(); my $got = $r.named(a => $v); inc(); "$got$v" }
is (^3).map({ captured() }).join(' '), '23 23 23', 'a variable a closure shares';

# Constructors take outer variables too.
class Point { has $.x; has $.y; has @.z }
$outer = 2;
sub point() { Point.new(x => $outer, y => $text) }
is (^3).map({ $outer++; my $p = point(); "{$p.x}{$p.y}" }).join(' '), '3x 4x 5x', 'a constructor';
sub fresh() { my $p = Point.new(x => $outer); $outer++; $p.x }
is (^3).map({ fresh() }).join(' '), '5 6 7', '... which copies the value';
sub point-later() { Point.new(x => $outer, y => ($outer = 0)) }
is (^2).map({ $outer = 4; point-later().x }).join(' '), '0 0', '... after a later argument wrote it';
class Built { has $.x; submethod BUILD(:$x! is rw) { $!x = $x; $x = 100 } }
sub built() { my $b = Built.new(x => $outer); "{$b.x} $outer" }
$outer = 1;
is built(), '1 100', '... or hands on the variable, for BUILD to write';
$outer = 2;
is built(), '2 100', '... each time';

# A wrapped method.
class Late { method m(:$a) { $a } }
my $late = Late.new;
sub late() { my $v = 1; my $got = $late.m(a => $v); "$got$v" }
my $handle = Late.^lookup('m').wrap(-> $self, |c { 'w' ~ callsame });
is (^3).map({ late() }).join(' '), 'w11 w11 w11', 'a wrapper answers';
Late.^lookup('m').unwrap($handle);
is (^3).map({ late() }).join(' '), '11 11 11', 'and after unwrap';
