use Test;
use MONKEY-TYPING;

# Once a program has started a thread, methods read a shared array through a
# copy. Nothing of that may show.
plan 45;

await start { 1 };

{
    my @a = 1, 2, 3;
    $_ = 'w' for @a.flat;
    is-deeply @a, ['w', 'w', 'w'], '.flat hands out the elements themselves';
    my @b = 1, 2, 3;
    .++ for @b.flat.list;
    is-deeply @b, [2, 3, 4], '... through .list too';
}
{
    my @a = 1, 2, 3;
    $_++ for @a.skip;
    is-deeply @a, [1, 3, 4], '.skip';
    $_++ for @a.skip(2);
    is-deeply @a, [1, 3, 5], '.skip(2)';
    is-deeply @a.skip(* - 1).List, (5,), '.skip with a Callable';
}
{
    my @a = 1, 2, 3;
    my \first = @a.iterator.pull-one;
    first = 9;
    is-deeply @a, [9, 2, 3], '.iterator';
    my $iterator = @a.iterator;
    $iterator.pull-one for ^3;
    @a.push(4);
    is $iterator.pull-one, 4, '... which reads an element added later';
}
{
    my int @n = 1, 2, 3;
    is-deeply @n.flat.List, (1, 2, 3), '.flat of a native array';
    is-deeply @n.skip.List, (2, 3), '.skip of one';
    is @n.iterator.pull-one, 1, '.iterator of one';
}

# splice in a closure: the array is then in a cell the threads could share.
{
    my Int @a = 1, 2, 3;
    my &wrong = { @a.splice(1, 0, 'x') };
    dies-ok { wrong }, 'splice checks the type of what it inserts';
    my Int @same = 1, 2, 3;
    is-deeply @a, @same, '... before it changes the array';
    my &right = { @a.splice(1, 1, 7, 8) };
    my Int @removed = 2;
    is-deeply right(), @removed, 'the removed elements keep the type';
    my Int @spliced = 1, 7, 8, 3;
    is-deeply @a, @spliced, 'the new ones are in';
}
{
    my @a = 1, 2, 3;
    my &cut = { @a.splice(1, *-1, 5) };
    cut;
    is-deeply @a, [1, 5, 3], 'splice with a Callable size';
    my &last = { @a.splice(*-1) };
    last();
    is-deeply @a, [1, 5], 'splice with a Callable offset';
    my &far = { @a.splice(7, 1) };
    throws-like { far }, X::OutOfRange, 'splice past the end';
}
{
    my Int() @a = 1, 2;
    my &grow = {
        @a.append('3');
        @a.push('4');
        @a.unshift('0');
        @a.prepend('-1');
    };
    grow;
    is-deeply @a.List, (-1, 0, 1, 2, 3, 4), 'elements are coerced to the element type';
}

{
    my class Holder {
        has $.list is built(:bind) handles <push append pop shift unshift prepend splice>;
    }
    my @a = 1, 2;
    my $holder = Holder.new(list => @a);
    $holder.push(3);
    is-deeply @a, [1, 2, 3], 'a delegated push';
    $holder.append(4, 5);
    is $holder.pop, 5, 'a delegated pop';
    is $holder.shift, 1, 'a delegated shift';
    $holder.unshift(0);
    $holder.prepend(8);
    $holder.splice(1, 1);
    is-deeply @a, [8, 2, 3, 4], 'all of them change the array';
}

{
    my @a = 42;
    @a[1] = @a;
    like @a.gist, /^ '(\\Array_' \d+ ' = [42 Array_' \d+ '])' $/, '.gist of an array in itself';
    like @a.raku, /^ '((my @Array_' \d+ ') = [42, @Array_' \d+ '])' $/, '.raku of one';
    my %h = a => 1;
    %h<b> = %h;
    like %h.gist, /^ '(\\Hash_' \d+ ' = {a => 1, b => Hash_' \d+ '})' $/, '.gist of a hash in itself';
    my @b = 7;
    is-deeply (@b, $(@b), @b).raku, '([7], $[7], [7])', 'one array held in two ways';
}

{
    my @a[2;2] = (1, 2), (3, 4);
    my $row = @a[1];
    is $row.raku, 'Array.new(:shape(2,), [3, 4])', '.raku of a row';
    my @copy := $row.Array;
    is @copy.raku, 'Array.new(:shape(2,), [3, 4])', '.Array of a row keeps the shape';
    @copy[0] = 0;
    is @a[1;0], 3, '... and is a copy';
}

{
    augment class Array {
        method sort(|c) { 'sorted:' ~ callsame().join(',') }
    }
    is [3, 1, 2].sort({ $^b <=> $^a }), 'sorted:3,2,1', 'callsame of an augmented method that takes a block';
}

{
    my @a = 1, 2, 3;
    is-deeply @a[1, 2]:p, (1 => 2, 2 => 3), 'a slice with :p';
    (@a[1]:p).value = 9;
    is-deeply @a, [1, 9, 3], 'the pair of one element writes to the array';
    undefine @a;
    is-deeply @a, [], 'undefine';
}

{
    my @endless = 1..Inf;
    ok @endless ~~ @endless, 'an endless array matches itself';
    my @alias := @endless;
    ok @endless ~~ @alias, '... by another name too';
    my @regexes = /b/, 2;
    ok @regexes ~~ @regexes, 'and one whose elements do not match themselves';
    ok @regexes eqv @regexes, '... which is eqv to itself';
}

# The copy a method reads is the same kind of object.
{
    my role Named { method name() { 'named' } }
    my %h = a => 1;
    %h does Named;
    ok %h ~~ Named, 'a Hash with a role still does it';
    my @a = 1, 2;
    @a does Named;
    my $holder := @a;
    ok $holder ~~ Named, 'an Array too';
    is @a.List.elems, 2, '... and has its elements';
    my %nested = x => %(a => 1), y => [1, 2];
    is %nested.raku, '{:x(${:a(1)}), :y($[1, 2])}', '.raku shows the containers of the values';
    my @loop = 42;
    @loop[1] = @loop;
    is @loop.gist, @loop.gist, 'the name of an array in itself stays the same';
    my @long = 1..200;
    is @long.gist.words.elems, 101, 'a long array is cut';
}

# An element that is not there, stored in its own array by several threads.
if $*RAKU.compiler.name eq 'mutsu' {
    my @a = [1, 2], [3, 4];
    my $go = True;
    my @workers = (^2).map: {
        start {
            while $go {
                try {
                    @a = @a[0] ~~ Array ?? ([1, 2], [3]) !! @a[0] xx 40;
                    @a.append(@a[0] xx 30);
                    @a.splice(0, 20);
                }
            }
        }
    };
    sleep 0.7;
    $go = False;
    await Promise.anyof(Promise.allof(@workers), Promise.in(20));
    ok @workers.all.status ~~ Kept, 'threads that fill an array from its own elements come to an end';
    ok @a.elems ~~ Int, '... and the array can be read';
}
else {
    skip 'rakudo does not promise anything for an array changed by two threads', 2;
}
