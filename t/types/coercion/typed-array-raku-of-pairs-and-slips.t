use Test;

# How typed arrays, mixins and slips render, and what makes the elements of a
# typed array (#25105).

plan 5;

subtest 'a pair as an element of a typed array' => {
    plan 5;
    my Pair @a = a => 1, :b;
    is @a.raku, 'Array[Pair].new("a" => 1, "b" => Bool::True)', 'is written with =>';
    is-deeply @a.raku.EVAL, @a, 'so that it comes back as an element';
    my Pair @n = a => (b => 1);
    is @n.raku, 'Array[Pair].new("a" => :b(1))', 'a nested pair keeps its short form';
    is [@a[0],].raku, '[:a(1)]', 'an untyped array too';
    my class A { has Pair @.a }
    is A.new(a => (a => 1)).raku, 'A.new(a => Array[Pair].new("a" => 1))', 'in an attribute';
}

subtest 'an itemized initializer' => {
    plan 5;
    my $list = (1, 2);
    my List @l = $list;
    is @l.raku, 'Array[List].new($(1, 2))', 'is one element where the type takes it';
    my $array = [1, 2];
    my Positional @p = $array;
    is @p.elems, 1, '... or a role of it';
    my List @literal = $(1, 2);
    is @literal.elems, 1, '... written in place';
    throws-like { my Int @i = $list }, X::TypeCheck::Assignment, 'and refused where not';
    my Int @i = @$list;
    is-deeply @i.List, (1, 2), 'its elements are asked for with @';
}

subtest 'a value with a Str mixed in' => {
    plan 8;
    is [(5 but "x"),].raku, '[x]', 'is written by its Str in a list';
    is {a => (5 but "x")}.raku, '{:a(x)}', '... in a hash';
    is (5 but "x").Bag.raku, '(x=>1).Bag', '... in a Bag';
    is (5 but "x").Set.raku, 'Set.new(x)', '... in a Set';
    is (1.5 but "x").raku, '<3/2>', 'a Rat is written as a fraction';
    is (1.5 but role {}).raku, '<3/2>', '... with any role';
    is (2.5e0 but "x").raku, 'xe0', 'a Num gets its exponent';
    throws-like { ("a" but 3, 1).sum }, X::Str::Numeric, 'sum reads the text of a Str';
}

subtest 'a slip as an element' => {
    plan 4;
    my %h = z => slip(1, 2);
    is %h.raku, '{:z($(slip(1, 2)))}', 'is an item in a hash';
    is %h<z>.raku, '$(slip(1, 2))', '... and read as one';
    my @b = %h<z>;
    is @b.elems, 1, '... which does not flatten';
    my @a;
    @a[0] = slip(1, 2);
    is @a.raku, '[slip(1, 2),]', 'is written bare in an array';
}

subtest 'Array.new of something Associative' => {
    plan 5;
    is-deeply Array.new({a => 1}), [a => 1], 'takes the pairs of a hash';
    is-deeply Array.new(Map.new((a => 1))), [a => 1], '... of a Map';
    is-deeply Array.new(set(1)), [1 => True], '... of a Set';
    is Array.new({a => 1}, 2).elems, 2, 'but not of one among others';
    my class A is Array { }
    is A.new({a => 1})[0].^name, 'Pair', 'a subclass does the same';
}
