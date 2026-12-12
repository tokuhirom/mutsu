use Test;

# A `Nil` sent on a Channel is an element, not the end of the channel.
# From Supply::Folds' synopsis, which sends `.made` (Nil for a failed parse).

plan 6;

{
    my $c = Channel.new;
    $c.send(Nil); $c.send([1, 2]); $c.close;
    is-deeply @$c, (Nil, [1, 2]), '.list keeps a sent Nil';
}
{
    my $c = Channel.new;
    $c.send(Nil); $c.send(5); $c.close;
    is-deeply $c.receive, Nil, '.receive returns a sent Nil';
    is $c.receive, 5, 'and the next value after it';
    throws-like { $c.receive }, X::Channel::ReceiveOnClosed, 'then the channel is closed';
}
{
    my $c = Channel.new;
    $c.send(Nil); $c.send(2); $c.close;
    is-deeply $c.Array, [Any, 2], '.Array stores a sent Nil as Any';
}
{
    my $c = Channel.new;
    $c.send(Nil); $c.send(1); $c.close;
    my @seen;
    for $c.list { @seen.push: $_.raku }
    is @seen, <Nil 1>, 'for over .list sees a sent Nil';
}
