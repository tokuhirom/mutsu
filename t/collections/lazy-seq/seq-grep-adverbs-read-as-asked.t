use Test;

# `.grep` with `:k`, `:kv` or `:p` matches an element as it is asked for the
# next answer, and reads its source no further (#24307).

plan 16;

my @log;
sub seen($x) { @log.push("m$x"); True }

sub log-of(&code) {
    @log = ();
    code();
    @log.join(' ')
}

my @a = 1..3;
is log-of({ @log.push("[$_]") for @a.grep({ seen($_) }, :k) }),
    'm1 [0] m2 [1] m3 [2]', 'an Array and :k';
is log-of({ @log.push("[{.key}-{.value}]") for (1..3).grep({ seen($_) }, :p) }),
    'm1 [0-1] m2 [1-2] m3 [2-3]', 'a Range and :p';
is log-of({ @log.push("[$_]") for (4, 5).grep({ seen($_) }, :kv) }),
    'm4 [0] [4] m5 [1] [5]', 'a List and :kv';
is log-of({ @log.push("[$_]") for (1..3).map({ @log.push("s$_"); $_ }).grep({ seen($_); $_ > 1 }, :k) }),
    's1 m1 s2 m2 [1] s3 m3 [2]', 'the callback of the source takes turns with the matcher';
is log-of({ @log.push(~(1..3).map({ @log.push("s$_"); $_ }).grep(* > 1, :k).head(1)) }),
    's1 s2 1', 'the source is read as far as the answer needs';

{
    @log = ();
    my $s = (1..5).grep({ seen($_) }, :k);
    is +@log, 0, 'nothing is matched at the call';
    is $s[1], 1, 'an element';
    is @log.join(' '), 'm1 m2', '... takes two matches';
    is $s.elems, 5, 'the rest is there';
    nok (1..3).map({ seen($_) }).grep(* > 1, :k).is-lazy, 'a list that ends is not lazy';
}

{
    my @b = 1..3;
    .value++ for @b.grep({ seen($_) }, :p);
    is-deeply @b, [2, 3, 4], 'the value of a :p answer is the element';
    for @b.grep({ seen($_) }, :kv) -> $k, $v is rw { $v = $k }
    is-deeply @b, [0, 1, 2], 'so is the one of a :kv answer';
    for @b.grep({ $_++; seen($_) }, :k) { }
    is-deeply @b, [1, 2, 3], 'the matcher gets the element';
    my $list = @b.grep({ seen($_) }, :p).List;
    $list[1].value = 9;
    is-deeply @b, [1, 9, 3], 'a List of :p answers holds the elements';
}

{
    my @grown = 1..2;
    my @keys;
    for @grown.grep({ seen($_) }, :k) { @grown.push(9) if $_ == 0; @keys.push($_) }
    is-deeply @keys, [0, 1, 2], 'an element pushed meanwhile is read';
}

is-deeply (1..6).grep({ seen($_); $_ %% 2 }, :kv).List, (1, 2, 3, 4, 5, 6), 'read whole';
