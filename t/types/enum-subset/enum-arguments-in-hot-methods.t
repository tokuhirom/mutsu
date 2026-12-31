use Test;

# Methods that take an enum value, repeated until they run compiled.
plan 10;

my constant N = 400;
enum Level <low mid high>;
enum Named (one => 'uno', two => 'dos');

class C {
    has $.kept;
    method keep($v)        { $!kept = $v }
    method same($v)        { $v }
    method name($v)        { $v.key }
    method text($v)        { "<$v>" }
    method plus($v)        { $v + 1 }
    method is-high($v)     { $v == high }
    method matches($v)     { $v ~~ Level }
    method typed(Level $v) { $v.value }
    method copy($v is copy) { my $was = $v; $v = 7; "$was $v" }
    method first($v, $w)   { my $k = self.same($v); $k === $v ?? $w !! $v }
}
my $o = C.new;
sub settled(&code) { my $r; $r = code() for ^N; $r }

$o.keep(mid) for ^N;
ok $o.kept === mid, 'stored in an attribute';
ok settled({ $o.same(high) }) === high, 'returned';
is settled({ $o.name(two) }), 'two', '.key';
is settled({ $o.text(mid) }), '<mid>', 'as text';
is settled({ $o.plus(high) }), 3, 'in arithmetic';
is-deeply (settled({ $o.is-high(high) }), settled({ $o.is-high(low) })), (True, False), 'compared';
is-deeply (settled({ $o.matches(low) }), settled({ $o.matches(1) })), (True, False), 'type-matched';
is settled({ $o.typed(high) }), 2, 'a typed parameter';
is settled({ $o.copy(low) }), 'low 7', '`is copy`';
is settled({ $o.first(two, one) }), 'uno', 'after another call';
