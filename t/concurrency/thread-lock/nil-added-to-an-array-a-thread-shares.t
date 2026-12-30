use Test;

# An array that a thread has seen takes a `Nil` as its default, like any other.

plan 9;

{
    my @r;
    await start { @r.push: Nil };
    is-deeply @r, [Any], 'push in the thread';
    @r.push: Nil;
    @r.unshift: Nil;
    is-deeply @r, [Any, Any, Any], 'push and unshift after it';
    @r.append: Nil;
    @r.prepend: Nil;
    is-deeply @r, [Any xx 5], 'append and prepend';
}
{
    my @r = 1, 2;
    await start { @r.push: Nil, 3 };
    is-deeply @r, [1, 2, Any, 3], 'one of several values';
}
{
    my Int @r;
    await start { @r.push: Nil };
    ok @r[0] === Int, 'a typed array';
    is @r.elems, 1, '... of one element';
}
{
    my @r is default(5);
    await start { @r.push: Nil };
    is-deeply @r[0], 5, 'an array with a default';
}
{
    my @r;
    my $done = Promise.new;
    my $c = Channel.new;
    start { $c.send(1); $c.close };
    $c.Supply.tap: { @r.push: Nil }, done => { $done.keep };
    await $done;
    is-deeply @r, [Any], 'in the callback of a tap';
}
{
    my int @r;
    await start { 1 };
    throws-like { @r.push: Nil }, Exception, 'a native array refuses it';
}
