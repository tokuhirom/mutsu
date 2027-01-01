use Test;

# #26047: the truth of a supply's or channel's list is whether it has an element.
# #26049: a `+slurpy` keeps such a list lazy.

plan 18;

sub done-at-once { supply { whenever Promise.in(.01) { done } } }

nok done-at-once.list, 'the list of a supply that emits nothing is False';
is done-at-once.list.so, False, '.so';
is done-at-once.list.Bool, False, '.Bool';
is !done-at-once.list, True, 'prefix !';
is (done-at-once.list ?? 'yes' !! 'no'), 'no', 'ternary';
is (done-at-once.list || 'other'), 'other', 'infix ||';
ok supply { emit 1 }.list, 'one element is enough';
{
    my $list = supply { emit 0; emit 2 }.list;
    ok $list, 'a false element is an element';
    is-deeply $list.List, (0, 2), '... and asking took nothing away';
}
{
    my $c = Channel.new;
    $c.close;
    nok $c.list, 'the list of a closed empty channel is False';
}
{
    my $c = Channel.new;
    $c.fail('bad');
    dies-ok { so $c.list }, 'a failed channel throws';
}

sub one-sigil(+@m) { @m[0] }
sub no-sigil(+m)   { m[0] }
for &one-sigil, &no-sigil -> &f {
    my $c = Channel.new;
    $c.send('first');
    my $called = start f $c.list;
    await Promise.anyof: $called, Promise.in(20);
    is $called.status, Kept, "{&f.name} is called while the channel is open";
    is $called.result, 'first', '... and reads what is there' if $called.status ~~ Kept;
}
{
    my $c = Channel.new;
    $c.send($_) for 1..3;
    $c.close;
    sub copied(+@m is copy) { @m.push(4); @m }
    is-deeply copied($c.list), [1, 2, 3, 4], 'a copy is an Array';
}
{
    my $c = Channel.new;
    $c.send($_) for 1..3;
    $c.close;
    sub twice(+@m) { @m.sum, @m.elems }
    is-deeply twice($c.list), (6, 3), 'the elements can be read twice';
}

# `+@x` is an Array of them, which can be written (the review of #26067).
{
    my $c = Channel.new;
    $c.send($_) for 1..3;
    $c.close;
    sub first-set(+@x) { @x[0] = 9; @x.^name, @x.List }
    is-deeply first-set($c.list), ('Array', (9, 2, 3)), 'a +@x of a channel list can be assigned to';
}
