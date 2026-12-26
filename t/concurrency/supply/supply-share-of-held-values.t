use v6;
use Test;

# `Supply.share` taps its source at once. What the source emits before anyone
# taps the shared Supply is gone, and so is its end.

plan 11;

{
    my @got;
    my $done = False;
    my $shared = Supply.from-list(1..3).share;
    ok $shared.live, 'the shared Supply is live';
    $shared.tap({ @got.push($_) }, done => { $done = True });
    is-deeply @got, [], 'the values of a list went by before the tap';
    nok $done, 'and so did its end';
}

{
    my (@seen, @got);
    Supply.from-list(1..3).do({ @seen.push($_) }).share.tap({ @got.push($_) });
    is-deeply @seen, [1, 2, 3], 'the stages before share see each value';
    is-deeply @got, [], 'the late tap sees none';
}

{
    my $source = Supplier.new;
    my $shared = $source.Supply.share;
    my (@early, @late);
    my ($early-done, $late-done) = False xx 2;
    $shared.tap({ @early.push($_) }, done => { $early-done = True });
    $source.emit(1);
    $source.done;
    $shared.tap({ @late.push($_) }, done => { $late-done = True });
    is-deeply @early, [1], 'a tap before the emit gets the value';
    ok $early-done, 'and the end';
    is-deeply @late, [], 'a tap after the end gets no value';
    nok $late-done, 'and no end';
}

throws-like { Supply.from-list(1..5).batch(2) }, Exception,
    message => /'Too many positionals passed; expected 1 argument but got 2'/,
    'batch takes its size by name only';
my @batches;
Supply.from-list(1..5).batch(:elems(2)).tap({ @batches.push(.List) });
is-deeply @batches, [(1, 2), (3, 4), (5,)], 'as :elems';
