use Test;

# `$obj[$i]`, `$obj{$k}`, their stores and `$obj(...)` on objects with their own
# accessor methods. Each form is used several times from one place: the first
# use resolves the method and the later ones take a remembered path.

my \ROUNDS = 3;
plan 33 * ROUNDS + 4;

class Row {
    has @.cells = 10, 20, 30;
    has %.names = a => 1, b => 2;
    has @.log;
    method AT-POS($i) { @!log.push("p$i"); @!cells[$i] }
    method AT-KEY($k) { @!log.push("k$k"); %!names{$k} }
    method ASSIGN-POS($i, $v) { @!cells[$i] = $v * 2 }
    method ASSIGN-KEY($k, $v) { %!names{$k} = "<$v>" }
    method CALL-ME($a, :$b = 0) { "called $a $b" }
}
class Typed { method AT-POS(Int:D $i) { $i.^name ~ $i } }
class Multi {
    multi method AT-POS(Int $i where * < 0) { "neg $i" }
    multi method AT-POS(Int $i) { "int $i" }
    multi method AT-POS(Str $i) { "str $i" }
    multi method AT-KEY(Str $k) { "key $k" }
    multi method AT-KEY(Int $k) { "number $k" }
}
class Writable {
    has @.a = 1, 2, 3;
    has %.h = x => 1;
    method AT-POS($i) is rw { @!a[$i] }
    method AT-KEY($k) is rw { %!h{$k} }
}
class Empty { method AT-POS($i) { Nil }; method AT-KEY($k) { Nil } }
class Dies { method AT-POS($i) { die "no $i" }; method AT-KEY($k) { fail "no key $k" } }
class Child is Row { method AT-POS($i) { 'child ' ~ callsame } }
role Indexed { method AT-POS($i) { "role $i" } }
class WithRole does Indexed { }
class Raw { method AT-POS(\i) { i.VAR.^name ~ i } }
class OnlyPos { method AT-POS($i) { $i } }
class Hashy is Hash { method AT-KEY($k) { "own $k" } }

sub checks {
    my $r = Row.new;
    is $r[1], 20, 'AT-POS';
    is $r<a>, 1, 'AT-KEY';
    my $i = 2;
    my $k = 'b';
    is $r[$i] ~ $r{$k}, '302', 'keys in variables';
    is $r.log.join(' '), 'p1 ka p2 kb', 'each method is called once per use';
    $r[1] = 7;
    is $r[1], 14, 'ASSIGN-POS';
    $r<c> = 5;
    is $r<c>, '<5>', 'ASSIGN-KEY';
    is $r(1), 'called 1 0', 'CALL-ME';
    is $r(1, :b(2)), 'called 1 2', 'with a named argument';
    is $r[0, 2].join(' '), '10 30', 'a slice';
    is $r[2 - 1], 14, 'a computed key';
    is $r[1.9], 14, 'a fractional index is truncated';

    my $t = Typed.new;
    is $t[3], 'Int3', 'a typed parameter';
    my $m = Multi.new;
    is $m[1], 'int 1', 'a multi by type';
    my $minus = -1;
    is $m[$minus], 'neg -1', 'by value';
    is $m[2], 'int 2', 'and back';
    is $m<x>, 'key x', 'a string key';
    is $m{5}, 'number 5', 'a number in braces';

    my $w = Writable.new;
    $w[1] = 9;
    is $w[1], 9, 'an `is rw` accessor is assigned through';
    $w[1]++;
    is $w[1], 10, 'and stepped';
    $w<x> += 4;
    is $w<x>, 5, 'and by key';
    is $w.a.join(' '), '1 10 3', 'into the attribute';

    my $e = Empty.new;
    is $e[0].defined, False, 'an accessor returning Nil';
    is $e<a>.defined, False, 'and by key';

    my $d = Dies.new;
    throws-like { $d[1] }, X::AdHoc, message => 'no 1', 'an exception propagates';
    my $f = $d<q>;
    is $f.defined, False, 'a Failure is returned';
    is $f.exception.message, 'no key q', 'and names the key';

    is Child.new[1], 'child 20', 'a child class deferring to its parent';
    is WithRole.new[4], 'role 4', "a role's accessor";
    is Raw.new[1], 'Int1', 'a sigilless parameter given a literal';
    my $v = 6;
    is Raw.new[$v].substr(*-1), '6', 'and given a variable';
    throws-like { OnlyPos.new<a> }, Exception, message => /'associative indexing'/, 'no AT-KEY';
    is Hashy.new<z>, 'own z', 'a Hash subclass with its own AT-KEY';
    my @objects = Row.new, Typed.new, Multi.new;
    is @objects.map({ $_[1] }).join(' '), '20 Int1 int 1', 'one place, several classes';
}
checks() for ^ROUNDS;

{
    my $o = OnlyPos.new;
    my sub two($x) { $x[1] }
    is two($o) + two($o), 2, 'before a role is mixed in';
    $o does role { method AT-POS($i) { 100 } };
    is two($o) + two($o), 200, 'after it';
}
{
    my $line;
    class Tracer { method AT-POS($i) { callframe(1).line } }
    my $t = Tracer.new;
    my @lines = (^3).map({ $t[0] });
    is @lines.unique.elems, 1, 'the caller is the same each time';
}
{
    multi sub postcircumfix:<[ ]>(OnlyPos $o, Str $s) { "operator $s" }
    my $o = OnlyPos.new;
    is (^3).map({ $o['a'] ~ $o[1] }).join(' '), 'operator a1 operator a1 operator a1', 'beside an own subscript operator';
}
