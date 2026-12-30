use Test;

# Rendering, matching, folding, flattening and assigning an array that other
# threads restructure. Unsynchronized concurrent mutation has no defined answer
# in Raku, so the last tests pin mutsu's guarantee, not a Raku one: every round
# finishes, with no panic and no corrupted heap.

plan 24;

# With a second thread around, containers are rendered from a copy. The copy
# must not show.
await start {
    my @a = 1, 2, 3;
    my $l = (@a, @a);
    is $l.gist, '([1 2 3] [1 2 3])', '.gist of nested arrays';
    is (@a, @a).raku, '([1, 2, 3], [1, 2, 3])', '.raku of nested arrays';
    is "$l[]", '1 2 3 1 2 3', 'interpolated nested arrays';
    is { k => @a }.raku, '{:k($[1, 2, 3])}', '.raku of an array in a hash';
    my @long = ^200;
    is (@long, 1).gist.words.elems, 102, 'the gist of a long nested array is cut';
    my Int @typed = 1, 2;
    is (@typed,).raku, '(Array[Int].new(1, 2),)', '.raku of a typed array in a list';
    my @loop = 1;
    @loop.push(@loop);
    like @loop.raku, /'Array_'/, '.raku of an array that holds itself';

    @a.push(4) if @a ~~ { .push(5) };
    is @a, (1, 2, 3, 5, 4), 'a block as the matcher gets the array itself';
    ok @a ~~ @a, 'an array matches itself';
    my @n = [1, 2], [3];
    any(@n).push(9);
    is @n, [[1, 2, 9], [3, 9]], 'a junction of arrays holds the arrays';
    $_++ for (@a, @typed).flat;
    is @a, (2, 3, 4, 6, 5), '.flat hands out the elements of nested arrays';
    is (-<<@a), (-2, -3, -4, -6, -5), '-<<@a';
    my $ = ++<<@a;
    is @a, (3, 4, 5, 7, 6), '++<<@a steps the elements';

    my @c = @a;
    @c[0] = 0;
    is @a[0], 3, 'an assigned array has elements of its own';
    @a = @a;
    is @a, (3, 4, 5, 7, 6), 'an array assigned to itself';
    @a = @a, 1;
    is @a.elems, 2, 'an array assigned a list that holds it';
}

# Rakudo itself can crash on what follows.
unless $*RAKU.compiler.name eq 'mutsu' {
    skip 'unsynchronized mutation', 8;
    exit;
}

# Run `&body` in three threads while three others empty and fill `@a`.
sub finishes(@a, &body) {
    await (^6).map: -> $i {
        start {
            for ^100 {
                if $i %% 2 { try body(@a) }
                else       { try { @a = (); @a.append(1, 2, 3, 4, 5, 6, 7, 8) } }
            }
        }
    }
    True
}

my @bodies =
    'assigning'       => { my int @c = @^a; my @d = @a; @a = @d },
    'rendering'       => { (@^a, @a).gist; (@a, @a).raku; "@a[]"; my $s = ~(@a, @a); [@a, @a].Str },
    'joining'         => { (@^a, @a).join(','); join ',', @a, @a },
    'matching'        => { @^a ~~ @a; (1, 2) ~~ @a },
    'folding'         => { sum @^a; max @a; min @a; minmax @a; any(@a) == 3 },
    'flattening'      => { (@^a, @a).flat.elems; flat(@a, @a).elems },
    'a hyper prefix'  => { -<<@^a };

for @bodies -> (:key($what), :value(&body)) {
    my int @i = ^8;
    my @p = ^8;
    ok finishes(@i, &body) && finishes(@p, &body), "$what while other threads restructure the array";
}

my int @shared = ^20;
await (^6).map: -> $i {
    start { for ^100 { try { if $i %% 2 { @shared = @shared } else { @shared.append(^20); @shared = ^20 } } } }
}
pass 'native arrays assigned and appended to at once';

