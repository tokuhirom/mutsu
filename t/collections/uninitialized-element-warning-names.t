use Test;

# The name a "Use of uninitialized value" warning gives an element, and the
# warnings and `Str` methods of undefined elements in a stringified collection
# (#23062). Every expectation is Rakudo 2026.11's.
plan 93;

sub warned(&code) {
    my @seen;
    code();
    CONTROL { when CX::Warn { @seen.push: .message.lines[0]; .resume } }
    @seen.map({ .comb(/ 'uninitialized value ' <( .*? )> ' '? 'of type'/)[0] // $_ }).join('|')
}
# The name between "value" and "of type"; empty for an unnamed one.
sub names(&code, Str $expected, Str $what) {
    is warned(&code), $expected, $what;
}

my @a = Int, 1;
my %h = k => Int;
my $i = 0;
my $k = 'z';
names { @a[$i].Str },       '@a',      'an element by a variable index';
names { @a[$i + 5].Str },   '@a[5]',   'a missing element by a computed index';
names { @a[*-2].Str },      '@a',      'an element from the end';
names { %h{$k}.Str },       "\%h\{'z'}", 'a missing hash element by a variable key';
names { "x@a[$i]y" },       '@a',      'an interpolated element';
{
    my @m = [Int],;
    names { @m[0][0].Str }, 'element',    'an element of a nested array';
    names { @m[0][3].Str }, 'element[3]', 'a missing element of a nested array';
    my $r = [Int];
    names { $r[0].Str },    'element',    'an element of an array in a scalar';
    my %n;
    names { %n<a><b>.Str }, "element\{'b'}", 'an element of a missing hash';
    my %o{Int} = 5 => Int;
    names { %o{5}.Str },    '%o',            'an object hash element';
    names { %o{6}.Str },    'element of %o', 'a missing object hash element';
}
sub by-param(@x) { @x[0].Str }
names { by-param(@a) }, '@a', 'an array parameter keeps the name of its argument';
sub by-hash(%x) { %x<k>.Str }
names { by-hash(%h) },  '%h', 'so does a hash parameter';
class Attrs {
    has @.list = Int,;
    method private { @!list[0].Str }
    method public  { @.list[0].Str }
}
names { Attrs.new.private }, '@!list', 'an attribute element';
names { Attrs.new.public },  '@!list', 'an attribute element through the accessor form';

names { @a.map({ .Str }).sink },        '@a', 'the topic of map';
names { @a.map(*.Str).sink },           '@a', 'the * of map';
names { @a.map(-> $x { $x.Str }).sink }, '',  'a readonly parameter of map';
names { @a.grep({ .Str }).sink },       '@a', 'the topic of grep';
names { @a.first({ .Str }).sink },      '@a', 'the topic of first';
names { %h.values.map({ .Str }).sink }, '%h', 'the topic of a map over hash values';
names { @a>>.Str },                     '@a', 'a hyper method call';
names { .Str given @a[0] },             '@a', 'given an element';
names { given @a[9] { .Str } },         '@a[9]', 'given a missing element';
names { for @a[0] { .Str } },           '@a', 'for over one element';
{
    my @b = Int;
    names { @a.head(1).Array.elems; @b.map({ @a.map({ .Str }).sink; .Str }).sink }, '@a|@b', 'nested maps';
    names { @b.map({ .Str for (Int,) }).sink }, '', 'a loop inside map hides its topic';
    names { @b.map({ .Str given Int }).sink },  '', 'and so does given';
}
my $u = Int;
{
    my $v;
    my $w;
    my $c = \(:a($v), $w);
    names { prefix:<->($v) }, '$v', 'negation as a routine';
    names { prefix:<+>($v) }, '$v', 'numification as a routine';
    names { prefix:<~>($v) }, '$v', 'stringification as a routine';
    names { infix:<->($v, 1) }, '$v', 'the first argument of a named infix';
    names { infix:<+>(1, $w) }, '$w', 'the second argument of a named infix';
    names { $v R- 1 }, '$v', 'the second operand after reversal';
    names { 1 R- $w }, '$w', 'the first operand after reversal';
    names { $v R- $w }, '$w|$v', 'warnings follow reversed operand order';
    names { ($v, 1)[0] + 1 }, '$v', 'a variable in a list literal';
    names { (1, $v)[*-1].Str }, '$v', 'the last item in a list literal';
    names { \(:a($u), $v)[0] + 1 }, '$v', 'named arguments do not count as positions';
    names { \(:a($v))<a>.Str }, '$v', 'a named argument of a capture literal';
    names { $c[0] + 1 }, '$w', 'a stored positional argument';
    names { $c<a>.Str }, '$v', 'a stored named argument';
    my @holes;
    @holes[1] = 1;
    names { @holes[*-2] + 1 }, '@holes[0]', 'a hole counted from the end';
    names { for @holes { .Str } }, '@holes[0]', 'for names the hole';
    names { @holes.map({ .Str }).sink }, '@holes[0]', 'map names the hole';
    names { @holes.map(* + 1).sink }, '@holes[0]', 'a WhateverCode names the hole';
    names { @holes.reduce(* + *) }, '@holes[0]', 'reduce names a missing initial operand';
    names { reduce * + *, @holes }, '@holes[0]', 'routine reduce keeps the source';
    my @owners;
    for @holes { @owners.push(.VAR.name) }
    is @owners.join('|'), '@holes[0]|@holes', 'for restores the array descriptor';
    names { for @holes { for 1 { .Str }; .Str } }, '@holes[0]', 'nested for restores the hole';
    my @later = 1, 2;
    @later[3] = 4;
    names { @later.reduce(* + *) }, '@later[2]', 'reduce names a missing later operand';
    names { @later.reduce(&[+]) }, '@later[2]', 'an infix routine sees the same hole';
    my @present = Any, 1;
    names { @present.reduce(* + *) }, '@present', 'a present type object has the array name';
    names { @holes.grep({ .Str }).sink }, '@holes[0]', 'grep names the hole';
    names { @holes.first({ .Str }).sink }, '@holes[0]', 'first names the hole';
    nok @holes[0]:exists, 'reading the hole leaves it absent';
    my @s = 1 xx 18;
    @s[19] = Any;
    names { @s.first({ .Str; False }) }, '@s[18]|@s', 'first keeps the chunk offset';
    names { @s.first({ .Str; False }, :end) }, '@s|@s[18]', 'first scans backwards';
    names { @s.map({ .Str }).sink }, '@s[18]|@s', 'map restores the owner for a present Any';
    names { @s.grep({ .Str }).sink }, '@s[18]|@s', 'grep restores the owner for a present Any';
    names { @holes>>.Str }, '@holes[0]', 'hyper Str names the missing slot';
    names { @holes[1,0] >>+>> 1 }, '@holes[0]', 'hyper names the selected index';
    names { 1 <<+<< @holes[0,1] }, '@holes[0]', 'a slice on the right';
    names { @holes[0,1] >>+>> @later[0,2] }, '@holes[0]|@later[2]', 'two sliced sources';
    names { @holes>>.Numeric }, '@holes[0]', 'hyper Numeric names the missing slot';
    names { ($v, 1)>>.Str }, '$v', 'hyper Str sees a scalar in a list';
    names { ($w, 1)>>.Int }, '$w', 'hyper Int sees a scalar in a list';
    names { (Any, 1)>>.Str }, '', 'a later hyper has no stale descriptor';
    names { ($v, 1).sort }, '$v', 'sort compares the variable';
    names { ($v, 1).reduce(* + *) }, '$v', 'the first operand of reduce';
    names { (1, 2, $v).reduce(* + *) }, '$v', 'a later operand of reduce';
    names { ($v, 1).reduce(-> $a, $b { $a + $b }) }, '', 'a readonly parameter takes the value';
    names { (Any, 1).reduce(* + *) }, '', 'an anonymous operand stays anonymous';
    names { (Any, 1).sort }, '', 'sort does not invent a name';
}
names { $u.&{ .Str } }, '$u', 'the topic of a block called as a method';
{
    my &in-closure = { $u.&{ .Str } };
    names &in-closure, '$u', 'also for a variable a closure captured';
    my &called = { .Str };
    names { called($u) }, '$u', 'the topic of a block called with a variable';
}
is @a.map({ .VAR.name }).join(','), '@a,@a', '.VAR.name of an element topic';

# A block called as a method has the invocant's container as its topic.
{
    my $n = 1;
    $n.&{ $_ = 5 };
    is $n, 5, 'an assignment to the topic reaches the invocant';
    $n.&(-> $x is rw { $x++ });
    is $n, 6, 'and so does one to an is rw parameter';
    my @e = 1, 2;
    @e[1].&{ $_ = 7 };
    is @e, (1, 7), 'also when the invocant is an element';
    is 5.&{ $_ * 2 }, 10, 'a literal invocant';
}

# Undefined and user-stringified elements of a collection.
class Q { method Str { 'q' } }
is join(',', Q, Q), 'q,q', 'join() asks a type object for its Str';
is (Q, 1).join('-'), 'q-1', 'and so does .join';
my %q = a => Q.new;
is %q.join(','), "a\tq", 'Hash.join asks a value for its Str';
{
    my $text;
    names { $text = (1, 2).join(Int) }, '', 'an undefined separator warns';
    is $text, '12', 'and joins with the empty string';
    names { $text = %h.Str }, '', 'Hash.Str warns for an undefined value';
    is $text, "k\t", 'and renders it empty';
    names { $text = ([Int, 1], 2).join(',') }, '', 'a nested array warns too';
    is $text, ' 1,2', 'and renders its element empty';
}

# Numifying a type object.
enum E <x y>;
names { try +E }, '', '+E warns first';
throws-like { quietly +E }, X::Constructor::BadType, 'and an enum cannot be instantiated';
