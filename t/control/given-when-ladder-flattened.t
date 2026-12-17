use Test;

# A `given` whose body is a `when`/`default` ladder with literal matchers and
# call-free clause bodies runs as jumps (ADR-22515). Every case here must give
# what the compound `given` gives (`MUTSU_GIVEN_FLATTEN=off`).

plan 14;

sub ladder($x) {
    given $x {
        when 0 { "zero" }
        when 1 { "one" }
        when "two" { "TWO" }
        default { "other" }
    }
}
is ladder(0), "zero", 'first clause';
is ladder(1), "one", 'second clause';
is ladder("two"), "TWO", 'a string matcher';
is ladder(7), "other", 'the default';

{
    my $n = 0;
    for ^30 -> $i {
        given $i % 3 {
            when 0 { $n = $n + 1 }
            when 1 { $n = $n + 2 }
            default { $n = $n + 3 }
        }
    }
    is $n, 60, 'statement position in a loop';
}

{
    my @seen;
    for ^4 -> $i {
        given $i {
            when 1 { next }
            when 2 { last }
            default { @seen.push($i) }
        }
    }
    is-deeply @seen, [0], 'next and last out of a clause';
}

{
    my $r = do given 5 { when 5 { my $x = 2; $x * 3 }; default { 0 } };
    is $r, 6, 'a clause body with its own my';
}

{
    my $t = 0;
    given 3 {
        $t = 10;
        when 3 { $t = $t + 1 }
        default { $t = -1 }
    }
    is $t, 11, 'a statement before the first clause';
}

{
    $_ = "outer";
    given 1 { when 1 { my $q = 1 }; default { my $q = 2 } }
    is $_, "outer", 'the outer topic comes back';
}

{
    my $v = do given 2 { when 1 { "a" }; default { .succ } };
    is $v, 3, 'the default reads the topic';
}

{
    my $v = do given 4 { when 4 { $_ * 10 }; default { 0 } };
    is $v, 40, 'a clause reads the topic';
}

{
    my $v = do given 4 { when 9 { "a" }; default { } };
    is-deeply $v, Any, 'an empty default gives Any, as the compound form does';
}

{
    my @r = gather for 1..3 { given $_ { when 2 { take "two" }; default { take $_ } } };
    is-deeply @r, [1, "two", 3], 'inside a gather';
}

{
    my $hit;
    for ^3 { given $_ { when 1 { $hit = $_ }; default { } } }
    is $hit, 1, 'nested inside a for with a topic';
}
