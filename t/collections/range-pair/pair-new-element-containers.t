use Test;

# `Pair.new(k, @a[$i])` binds the element's container, and `@.attr.elems` /
# `.end` read the attribute; both have short paths, so every case runs in a
# loop.

plan 14;

my @a = 1, 2, 3;
my @p;
@p.push(Pair.new('k', @a[$_])) for ^3;
is @p.raku, '[:k(1), :k(2), :k(3)]', 'pairs of array elements';
@p[0].value = 9;
is @a[0], 9, 'the value is the element itself';
@a[1] = 8;
is @p[1].value, 8, 'a store to the element shows in the pair';
@a = 5, 6, 7;
is @p[2].value, 3, 'a new list assigned to the array leaves the pair alone';

my @k = 'x', 'y';
my @q;
@q.push(Pair.new(@k[$_], 1)) for ^2;
@k[0] = 'z';
is @q[0].key, 'x', 'the key is read out of its container';
is @q[0].key.VAR.^name, 'Str', 'and has none';
dies-ok { @q[0].key = 1 }, 'and cannot be assigned';

my @l;
my $i = 3;
@l.push(Pair.new(($i, @k[$_]), @k[$_])) for ^2;
$i = 4;
is @l[1].key[0], 4, 'a variable in a list key stays bound';
@l[1].key[1] = 'w';
is @k[1], 'w', 'an element in a list key stays bound';
is @l[1].value, 'w', 'and is the element of the value';

my %h = a => 1;
my @s;
@s.push(Pair.new('z', %h{$_})) for <a b>;
@s[1].value = 2;
is-deeply %h, {a => 1, b => 2}, 'a missing hash element is made on the first store';

class C {
    has @.v;
    has %.h;
    method counts() { do for ^3 { @.v.push($_); (@.v.elems, @.v.end, @!v.elems, @!v.end, @.v.sum, @!v.Int, %.h.elems, %!h.elems) } }
    method replaced() { my @r; for ^3 -> $n { @!v = ^$n; @r.push(@.v.elems, @!v.elems) }; @r }
    method lazy() { @!v = 1 .. *; @.v.elems }
}
is C.new(h => {a => 1}).counts.raku,
    '((1, 0, 1, 0, 0, 1, 1, 1), (2, 1, 2, 1, 1, 2, 1, 1), (3, 2, 3, 2, 3, 3, 1, 1))',
    'counts of attributes that grow';
is C.new.replaced.raku, '[0, 0, 1, 1, 2, 2]', 'counts of attributes that are replaced';
throws-like { C.new.lazy }, X::Cannot::Lazy, 'a lazy attribute has no count';
