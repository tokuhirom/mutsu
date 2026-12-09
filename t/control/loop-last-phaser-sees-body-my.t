use Test;

# A loop's LAST phaser runs in the last iteration's lexical scope: a `my`
# declared in the loop body is that iteration's variable there, not an outer
# variable of the same name. Alma's `Q::StatementList.run` returns its last
# statement's value this way (REA sweep #20342).

plan 7;

my $value = 'OUTER';

sub last-value(@s) {
    for @s -> $s {
        my $value = $s * 10;
        LAST { return $value }
    }
    'none';
}
is last-value([1, 2, 3]), 30, 'LAST sees the body-level my of the last iteration';
is last-value([]), 'none', 'and does not run for an empty loop';

my @seen;
for 1..3 -> $i {
    my $value = "it$i";
    LAST { @seen.push($value) }
}
is-deeply @seen, ['it3'], 'with an outer variable of the same name in scope';

@seen = ();
for 1..5 -> $i {
    my $value = "it$i";
    last if $i == 2;
    LAST { @seen.push($value) }
}
is-deeply @seen, ['it2'], 'an explicit last leaves the iteration that ran it';

@seen = ();
for 1..2 -> $i {
    my @a = $i xx 2;
    my %h = :k($i);
    LAST { @seen.push(@a.elems, %h<k>) }
}
is-deeply @seen, [2, 2], 'array and hash declarations too';

@seen = ();
for 1..2 -> $i {
    my $value = $i;
    $value += 100;
    LAST { @seen.push($value) }
}
is-deeply @seen, [102], 'it sees the variable after later assignments';

is $value, 'OUTER', 'the outer variable is untouched';
