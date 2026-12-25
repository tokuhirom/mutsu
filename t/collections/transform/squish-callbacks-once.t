use Test;

# `.squish(:as, :with)` runs a callback as an element is read, once.

plan 27;

{
    my $ran = 0;
    my $s = (1, 2, 3).squish(:as({ $ran++; $_ }));
    is $ran, 0, 'the call runs nothing';
    my $i = $s.iterator;
    is $ran, 0, '... nor does .iterator';
    is $i.pull-one, 1, 'the first element';
    is $ran, 1, '... runs :as once';
    is $i.pull-one, 2, 'the second';
    is $ran, 2, '... once more';
    is $i.pull-one, 3, 'the third';
    ok $i.pull-one =:= IterationEnd, 'the end';
    is $ran, 3, 'once per element';
}
{
    my $ran = 0;
    my $i = (1, 2, 3, 2, 1, 0).squish(:with({ $ran++; $^a == $^b })).iterator;
    $i.pull-one;
    is $ran, 0, 'the first element is compared with nothing';
    $i.pull-one;
    is $ran, 1, 'the second with the first';
}
{
    my $ran = 0;
    my @kept = (1, 1, 2, 2, 1).squish(:as({ $ran++; $_ }));
    is-deeply @kept, [1, 2, 1], 'stored in an array';
    is $ran, 5, '... once per element';
}
{
    my @seen;
    for (1, 1, 2).squish(:as({ @seen.push($_); $_ })) { @seen.push("got $_") }
    is-deeply @seen, [1, "got 1", 1, 2, "got 2"], 'a loop runs between the callbacks';
}

my @a = 1, 1, 2, 1;
is-deeply @a.squish(:as(*+0)).WHAT, Seq, 'a Seq';
nok @a.squish(:as(*+0)).is-lazy, '... that is not lazy';
is @a.squish(:as(*+0)).elems, 3, '.elems';
is ~@a.squish(:as(*+0)), '1 2 1', '.Str';
is @a.squish(:with(&[==])).gist, '(1 2 1)', '.gist';
is @a.squish(:as(*+0)).raku, '(1, 2, 1).Seq', '.raku';
is-deeply @a.squish(:as(*+0))[1], 2, 'a subscript';
is-deeply (@a.squish(:as(*+0)) »+» 1).List, (2, 3, 2), 'a hyper operator';
is-deeply squish(:as(*+0), @a).List, (1, 2, 1), 'the routine';
is-deeply (5).squish(:as(*+0)).List, (5,), 'one value';
is-deeply ().squish(:as(*+0)).List, (), 'no value';
is-deeply (1, 1, 2).squish(:as(*+0)), (1, 2).Seq, 'eqv another Seq';
{
    my $s = @a.squish(:as(*+0));
    $s.sink;
    throws-like { $s.List }, X::Seq::Consumed, 'reading it twice';
}
