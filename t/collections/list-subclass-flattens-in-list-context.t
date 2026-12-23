use Test;

# An instance of an Array/List/Hash subclass is a list wherever a plain Array or
# Hash is one: it flattens when bare and is one item when a `$` holds it (#23220).

plan 60;

class A is Array {}
class L is List {}
class H is Hash {}
class I does Iterable { method iterator { (7, 8, 9).iterator } }

my \arr = A.new(3, 1, 2);
my \hsh = H.new; hsh<k> = 1; hsh<l> = 2;
my $item = arr;
my $hash-item = hsh;
my @bound := arr;
my %bound := hsh;

sub flat-args(*@x) { @x.elems }
sub one-arg(+@x) { @x.elems }
sub raw-args(**@x) { @x.elems }

# flattening parameters
is flat-args(arr), 3, '*@x takes the elements';
is flat-args(arr, 4), 4, '*@x takes the elements among other arguments';
is flat-args(@bound, 4), 4, '*@x through an @ name';
is flat-args(hsh, 4), 3, '*@x takes the pairs of a Hash subclass';
is flat-args(%bound, 4), 3, '*@x through a % name';
is flat-args(L.new(1, 2), 4), 3, '*@x takes the elements of a List subclass';
is flat-args(I.new, 4), 4, '*@x iterates an Iterable object';
is flat-args($item), 1, 'a $-held instance is one argument';
is flat-args($item, 4), 2, 'a $-held instance is one of the arguments';
is flat-args($hash-item, 4), 2, 'and so is a $-held Hash subclass';
is one-arg(arr), 3, '+@x takes its single argument apart';
is one-arg(arr, 4), 2, '+@x keeps two arguments';
is one-arg(hsh), 2, '+@x takes the pairs of a Hash subclass';
is one-arg(%(a => 1, b => 2, c => 3)), 3, '+@x takes the pairs of a plain Hash';
is one-arg(I.new), 1, '+@x keeps an object that only does Iterable';
is one-arg($item), 1, '+@x keeps a $-held instance';
is raw-args(arr, 4), 2, '**@x keeps the arguments';

# elements, attributes
my @holds = arr, 5;
is @holds.elems, 2, 'a list assignment keeps the instance as one element';
is flat-args(@holds[0]), 1, 'an array element is one item';
my %holds = a => arr;
is flat-args(%holds<a>), 1, 'a hash element is one item';
class Q { has $.w; method own { flat-args($!w) } }
is flat-args(Q.new(w => arr).w), 3, 'an accessor hands out the bare object';
is Q.new(w => arr).own, 1, 'the attribute itself holds it as one item';

# flat, append, prepend
is (arr, 4).flat.elems, 4, 'flat descends into a bare instance';
is ($item, 4).flat.elems, 2, 'and not into a $-held one';
is flat(hsh, 4).elems, 3, 'flat descends into a Hash subclass';
is (arr, arr).flatmap({ $_ }).elems, 6, 'flatmap flattens what the block returns';
is (gather { take arr; take 4 }).flat.elems, 4, 'flat of a gather';
my @r;
@r.append(arr);
is @r.elems, 3, 'append takes one argument apart';
@r.append(arr, 4);
is @r.elems, 5, 'append keeps two arguments';
@r = ();
@r.prepend(arr);
is @r.elems, 3, 'prepend takes one argument apart';
@r = ();
@r.append($item);
is @r.elems, 1, 'append keeps a $-held instance';
@r = ();
@r.push(arr);
is @r.elems, 1, 'push keeps the instance';

# the routines
is-deeply sort(arr).List, (1, 2, 3), 'sort';
is-deeply reverse(arr).List, (2, 1, 3), 'reverse';
is max(arr), 3, 'max';
is min(arr), 1, 'min';
is-deeply grep({ $_ > 1 }, arr).List, (3, 2), 'grep';
is first({ $_ < 3 }, arr), 1, 'first';
is join('-', arr, 4), '3-1-2-4', 'join';
is set(arr).elems, 3, 'set';
is bag(arr).total, 3, 'bag';
is any(arr).raku, 'any(3, 1, 2)', 'any';
is slip(arr).elems, 3, 'slip';
is sprintf('%d %d %d', arr), '3 1 2', 'sprintf';

# hash initializers
my %h = hsh, z => 1;
is-deeply %h.keys.sort.List, <k l z>, 'a Hash subclass splices its pairs';
%h = hsh;
is-deeply %h, %(k => 1, l => 2), 'a Hash subclass alone';
%h = $hash-item;
is %h.elems, 2, 'a $-held one alone';
throws-like { my %n = z => 1, $hash-item }, X::Hash::Store::OddNumber,
    'a $-held one among other pairs is a key';

# what a $ holds stays an item after a write through it
{
    my $a1 = A.new; $a1.push(1); $a1.append(2, 3); $a1[0] = 4;
    is ($a1, 5).flat.elems, 2, 'after push, append and an element store';
    is $a1.elems, 3, 'the writes arrived';
    my $h1 = H.new; $h1<a> = 1; $h1<b>++; $h1.push: (c => 1);
    is ($h1, 5).flat.elems, 2, 'after Hash element stores and push';
    is $h1.elems, 3, 'the writes arrived';
}

# .raku shows the container
is ($item, 4).raku, '($[3, 1, 2], 4)', 'a $-held instance in a List';
is (arr, 4).raku, '([3, 1, 2], 4)', 'a bare one in a List';
is [arr, 4].raku, '[[3, 1, 2], 4]', 'an Array element shows no $';
is Q.new(w => arr).w.raku, '[3, 1, 2]', 'an accessor result';

# iteration
is (gather for arr { take $_ }).elems, 3, 'for over a bare instance';
is (gather for $item { take $_ }).elems, 1, 'for over a $-held one';
is (gather for arr, 4 { take $_ }).elems, 2, 'for over two items';
ok $item === arr, 'the item is still the same object';
