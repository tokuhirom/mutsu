use Test;

# Adding several elements, or a list's elements, to an array.

plan 55;

class Thing { has $.n; method Str { "thing $!n" } }
my @src = 1, 2;
my @outer;
sub outer-push { @outer.push(|@src); @outer.append(@src); @outer.push(8, 9) }

for 1..2 {
    my @a;
    is @a.push(1, 2).raku, '[1, 2]', 'push of two answers the array';
    @a.push(|@src);
    is @a.raku, '[1, 2, 1, 2]', 'push of a slip';
    @a.push(|());
    is +@a, 4, 'push of an empty slip';
    @a.push(@src, 5);
    is @a.raku, '[1, 2, 1, 2, [1, 2], 5]', 'push keeps a list whole';
    is +@a, 6, 'its count';

    my @b = 0,;
    is @b.append(@src).raku, '[0, 1, 2]', 'append of an array';
    @b.append((3, 4));
    @b.append(5);
    @b.append(6, 7);
    is @b.raku, '[0, 1, 2, 3, 4, 5, 6, 7]', 'of a list, a value and two values';
    @b.append($(8, 9));
    is @b.elems, 9, 'of an item';
    @b.append(@b);
    is @b.elems, 18, 'of itself';
    @b.append(@src, 1);
    is @b.elems, 20, 'of a list and a value';
    @b.append(|@src, 3);
    is @b.elems, 23, 'of a slip and a value';

    my @c = 9,;
    is @c.unshift(1, 2).raku, '[1, 2, 9]', 'unshift of two';
    @c.unshift(0);
    @c.unshift(|@src);
    is @c.raku, '[1, 2, 0, 1, 2, 9]', 'of one and of a slip';
    @c.prepend(@src);
    is @c.join(' '), '1 2 1 2 0 1 2 9', 'prepend of an array';
    is @c.shift, 1, 'and the front is taken from there';

    # The source keeps its own elements.
    my @d;
    @d.push(|@src);
    @d.append(@src);
    @d[0] = 7;
    @d[2]++;
    is @src.raku, '[1, 2]', 'the source is left alone';
    is @d.raku, '[7, 2, 2, 2]', 'while the elements are assignable';

    my @t;
    @t.push(Thing.new(n => 1), Thing.new(n => 2));
    is ~@t, 'thing 1 thing 2', 'objects';
    my @n;
    @n.push(Nil, 1);
    is @n.raku, '[Any, 1]', 'Nil is the default of an element';
    @n.push(1.Slip, 2);
    is @n.elems, 4, 'a Slip that no | asks for';
    my Int @typed;
    @typed.push(1, 2);
    dies-ok { @typed.push(1, 'x') }, 'a typed array checks each';
    dies-ok { @typed.append(<a b>) }, 'and each of a list';
    my @named;
    @named.push((a => 1), 2);
    is @named.elems, 2, 'a Pair is an element';
}
outer-push;
outer-push;
is @outer.join(' '), '1 2 1 2 8 9 1 2 1 2 8 9', 'an array of an outer scope';

my $scalar = [1];
$scalar.push(2, 3);
$scalar.append(@src);
is $scalar.raku, '$[1, 2, 3, 1, 2]', 'an array in a scalar';

my @holes; @holes[2] = 1;
my @from-holes;
@from-holes.append(@holes);
is @from-holes.raku, '[Any, Any, 1]', 'a source with holes';

# Built-in routines given a slip.
for 1..2 {
    is max(|@src), 2, 'max';
    is min(|@src, 0), 0, 'min with one more';
}

role Loud {
    has $.log = '';
    method append(|c) { $!log ~= 'a'; nextsame }
    method push(|c) { $!log ~= 'p'; nextsame }
}
my @loud does Loud;
@loud.append(@src);
@loud.push(3, 4);
is @loud.log, 'ap', 'methods of a composed role run';
is +@loud, 4, 'and add the elements';
