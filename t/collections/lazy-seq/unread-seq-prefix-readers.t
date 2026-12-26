use v6;
use Test;

# A `.map` or a gather nothing has read yet runs its code only as far as the
# reader of it goes (#24307).

plan 37;

my @log;
sub mapped() { @log = (); (1, 2, 3).map({ @log.push($_); $_ }) }
sub gathered() { @log = (); gather { for 1..3 { @log.push($_); take $_ } } }

for (:&mapped, :&gathered) -> (:key($name), :value(&source)) {
    {
        my $head = source().head(2);
        is @log, [], "$name: .head(2) reads nothing at the call";
        is $head.head, 1, "$name: the first of .head(2)";
        is @log, [1], "$name: which read one element";
    }
    {
        my $rest = source().head(*-1);
        is @log, [1], "$name: .head(*-1) reads one element ahead";
        is $rest.List, (1, 2), "$name: .head(*-1)";
    }
    {
        my $tail = source().tail(2);
        is @log, [], "$name: .tail(2) reads nothing at the call";
        is $tail.List, (2, 3), "$name: .tail(2)";
    }
    {
        my $rotated = source().rotate(2);
        is @log, [1, 2], "$name: .rotate(2) reads two elements at the call";
        is $rotated.List, (3, 1, 2), "$name: .rotate(2)";
    }
    is source().tail(*-1).List, (2, 3), "$name: .tail(*-1)";
    is source().rotate(-1).List, (3, 1, 2), "$name: .rotate(-1)";
    {
        my ($a, $b) = source();
        is @log, [1, 2], "$name: a declaration of two variables reads two";
        is ($a, $b), (1, 2), "$name: the variables";
    }
    {
        my ($a, $b);
        ($a, $b) = source();
        is @log, [1, 2], "$name: an assignment to two variables reads two";
    }
    {
        my $held = source();
        my ($a, $b) = $held;
        is @log, [1, 2], "$name: so does one from a variable";
    }
}

{
    my ($a, $b) = gather { my $i = 0; loop { take $i++ } };
    is $b, 1, 'an endless gather fills two variables';
}

{
    my ($a, $b);
    ($a, $b) = (gather { take 1; take 2; take 3; flunk 'ran too far' }).skip(1);
    is $b, 3, 'the statement does not run the rest of the source';
}

{
    my $seq = (1, 2, 3).map({ $_ });
    is-deeply ($seq xx 2).List, ((1, 2, 3), (1, 2, 3)), '$seq xx 2 of an unread .map';
    my $cached = (1, 2, 3).grep(* > 1).cache;
    is-deeply ($cached xx 2).List, ((2, 3), (2, 3)), '... and of a cached .grep';
    my \outer = (gather { take 1; take 2 }).map({ @log.push('m'); $_ });
    @log = ();
    is outer.head, 1, '.head of a .map over a gather';
    is @log, ['m'], '... calls the block once';
    my @sums = [\+] (1, 2, 3).map({ $_ });
    is @sums, [1, 3, 6], '[\+] of an unread .map';
}
