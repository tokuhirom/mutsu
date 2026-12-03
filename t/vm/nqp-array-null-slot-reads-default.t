use Test;
use nqp;

# A slot an `nqp::bindpos` past the end or an `nqp::setelems` grows in an
# Array's storage is a null. The Array reads it as its default -- `Any`, the
# element type object, or its `is default` value -- through `[i]`, `.raku`,
# `.gist`, iteration and `.map`, as on rakudo (#20085). A List over a buffer
# keeps reading such a slot as `Mu` (t/vm/nqp-setelems-grown-slot-is-null.t).

plan 22;

my @a = 1;
nqp::bindpos(nqp::getattr(@a, List, '$!reified'), 3, 'x');
is @a.raku, '[1, Any, Any, "x"]', 'bindpos past the end: .raku';
is @a[1].^name, 'Any', '[i] reads Any';
my $i = 2;
is @a[$i].^name, 'Any', '[$i] reads Any';
is @a.gist, '[1 (Any) (Any) x]', '.gist';
is (@a.map: *.^name).join(' '), 'Int Any Any Str', '.map';
my @seen;
for @a { @seen.push: .^name }
is @seen.join(' '), 'Int Any Any Str', 'for';
is @a.kv.raku, '(0, 1, 1, Any, 2, Any, 3, "x").Seq', '.kv';
nok @a[1]:exists, 'the slot does not exist';
my @copy = @a;
is @copy.raku, '[1, Any, Any, "x"]', 'list assignment copies Any';
@a[1] = 5;
is @a.raku, '[1, 5, Any, "x"]', 'a store fills the slot';

my @b = 1;
nqp::setelems(nqp::getattr(@b, List, '$!reified'), 3);
is @b.raku, '[1, Any, Any]', 'setelems: .raku';
is @b[2].^name, 'Any', 'setelems: [i]';
is @b.elems, 3, 'setelems: .elems';
nok @b[2]:exists, 'setelems: the slot does not exist';
is nqp::isnull(nqp::atpos(nqp::getattr(@b, List, '$!reified'), 1)), 1,
    'nqp::atpos still answers null';

my Int @t = 1;
nqp::setelems(nqp::getattr(@t, List, '$!reified'), 3);
is @t.raku, 'Array[Int].new(1, Int, Int)', 'typed: .raku';
is @t[1].^name, 'Int', 'typed: [i]';
is (@t.map: *.^name).join(' '), 'Int Int Int', 'typed: .map';

my @d is default(7) = 1;
nqp::bindpos(nqp::getattr(@d, List, '$!reified'), 2, 3);
is @d.raku, '[1, 7, 3]', 'is default: .raku';
is @d[1], 7, 'is default: [i]';
my @dseen;
for @d { @dseen.push: $_ }
is @dseen.join(' '), '1 7 3', 'is default: for';

my $c := nqp::create(IterationBuffer);
nqp::setelems($c, 2);
my @l = $c.List;
is @l.raku, '[Mu, Mu]', 'an Array assigned from a List keeps its Mu values';
