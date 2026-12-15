use Test;

# A `repeat { ... } until COND` (or `while COND`) loop in a gather body that
# is pulled lazily (a `for` over the gather) has to suspend at a `take` and
# carry on from there on the next pull. It used to end at the first
# suspension after its first batch, so the gather stopped short (~65 elements)
# while the condition was still false. Found through Algorithm::DawkinsWeasel,
# whose `evolution` gather runs `repeat { take self } until self!evolve`.

plan 8;

{
    my $n = 0;
    sub step { $n++; $n >= 200 }
    my $k = 0;
    for gather { repeat { take 1 } until step() } { $k++ }
    is $k, 200, 'a lazily pulled repeat/until gather yields every element';
    is $n, 200, 'and its condition ran until it was true';
}

{
    my class Evolver {
        has $.n = 0;
        method !step { $!n++; $!n >= 150 }
        method run { gather { repeat { take self } until self!step; take self } }
    }
    my $e = Evolver.new;
    my $k = 0;
    for $e.run { $k++ }
    is "$k $e.n()", '151 150', 'a method-driven repeat/until gather runs to the end (Algorithm::DawkinsWeasel)';
}

{
    my @log;
    my $i = 0;
    for gather { repeat { @log.push("t$i"); take $i; @log.push("a$i") } while ++$i < 3 } -> $v {
        @log.push("b$v");
    }
    is @log.join(' '), 't0 b0 a0 t1 b1 a1 t2 b2 a2',
        'the body resumes right after its take, interleaved with the consumer';
}

{
    my $i = 0;
    my @got;
    for gather { repeat { take $_ for ^2; $i++ } until $i >= 100 } { @got.push($_) }
    is @got.elems, 200, 'a loop nested in the repeat body resumes too';
    is @got[*-2, *-1].join(','), '0,1', 'and yields its elements in order';
}

{
    my $i = 0;
    my @got = gather { repeat { $i++; next if $i %% 2; take $i } until $i >= 150 }.head(70);
    is @got.elems, 70, 'next in a lazily pulled repeat body';
    is @got[*-1], 139, 'skips the right iterations';
}
