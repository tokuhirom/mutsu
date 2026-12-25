use v6;
use Test;

# What `[...]` reads and stores where the place is missing, or where the value
# is not `Positional` (#23190).

plan 47;

# A hash is one item, but `*` names as many places as it has elements.
{
    my %h;
    is-deeply (%h[*] = 5).elems, 0, 'storing into %h[*] of an empty hash stores nothing';
    is %h.elems, 0, '... and adds no key';
    lives-ok { %h[*]:delete }, 'deleting %h[*] of an empty hash';
    is-deeply (%h[*]:k).elems, 0, '%h[*]:k of an empty hash';
    is-deeply (%h[*]:v).elems, 0, '%h[*]:v of an empty hash';
    is-deeply (%h[*]:p).elems, 0, '%h[*]:p of an empty hash';
    %h[()] = 5;
    is %h.elems, 0, 'storing into an empty slice stores nothing';

    my %one = a => 1;
    throws-like { %one[*] = 5 }, Exception, message => /'immutable'/, '%h[*] = of one pair';
    throws-like { %one[*]:delete }, Exception,
        message => 'Can not remove elements from a Hash', '%h[*]:delete of one pair';

    my %two = a => 1, b => 2;
    throws-like { %two[*] = 5 }, Exception, message => /'immutable'/, '%h[*] = of two pairs';
    throws-like { %two[*]:k }, X::OutOfRange,
        message => 'Index out of range. Is: 1, should be in 0..0', '%h[*]:k of two pairs';
}
{
    my $h = {};
    $h[*] = 5;
    is $h.elems, 0, '$h[*] = of an empty hash in a scalar stores nothing';
    $h = { a => 1 };
    $h[*] = 5;
    is-deeply $h, 5, '$h[*] = of one pair replaces the variable';
    $h = { a => 1, b => 2 };
    throws-like { $h[*] = 5 }, Exception, message => /'immutable'/, '$h[*] = of two pairs';
    my $b = BagHash.new;
    $b[*] = 5;
    isa-ok $b, BagHash, '$b[*] = of an empty BagHash stores nothing';
}

# A `Uni` refuses a position it does not have.
{
    my $n = "abc".NFC;
    my $none = $n[5];
    isa-ok $none, Failure, 'a missing position of an NFC is a Failure';
    is $none.exception.message, 'Index out of range. Is: 5, should be in 0..2', '... naming it';
    $none.so;
    my $before = $n[* - 5];
    is $before.exception.message, 'Effective index out of range. Is: -2, should be in 0..2',
        'a computed position';
    $before.so;
    throws-like { $n[1, 5].join }, X::OutOfRange,
        message => 'Index out of range. Is: 5, should be in 0..2', 'a slice';
    is $n[1, 5].elems, 2, '... which holds the Failure';
    throws-like { $n[0 .. 5] }, X::OutOfRange,
        message => 'Index out of range. Is: 3, should be in 0..2', 'a range past the end';
    throws-like { $n[1, 5]:v }, X::OutOfRange, 'a slice with :v';
    throws-like { $n[1 .. 5]:k }, X::OutOfRange, 'a range with :k';
    is-deeply ($n[5]:k).elems, 0, 'one missing position with :k';
    is $n[1 .. *].join(' '), '98 99', 'a range without an end stops at the last codepoint';
    is $n[1 ^.. 2].join(' '), '99', 'a range without its start';
    is $n[2 ..^ 3].join(' '), '99', 'a range without its end';
    is $n[^2].join(' '), '97 98', 'an upto range';
    is $n[*].join(' '), '97 98 99', 'every codepoint';
    is $n[* - 1], 99, 'the last codepoint';
    is $n[* - 2 .. *].join(' '), '98 99', 'a computed range';
    is $n[(0, 1), 2].raku, '((97, 98), 99)', 'a nested slice keeps its shape';
    is $n["1"], 98, 'a position given as a string';
}

# A `Channel` lists its values; neither it nor a `Promise` has keys.
{
    my $c = Channel.new;
    $c.send($_) for 1, 2;
    $c.close;
    is-deeply $c[*].List, (1, 2), '$channel[*] lists the values';
    is-deeply $c[*].elems, 0, '... once';
    throws-like { $c[0, 1].join }, X::OutOfRange, 'a slice of a Channel';
    throws-like { $c<a>.sink }, Exception,
        message => 'Type Channel does not support associative indexing.', 'a key of a Channel';
    throws-like { $c<a>:delete }, Exception,
        message => 'Can not remove values from a Channel', 'deleting a key of a Channel';
    my $p = Promise.kept(3);
    is $p[*].elems, 1, '$promise[*] is the promise';
    throws-like { $p<a>.sink }, Exception,
        message => 'Type Promise does not support associative indexing.', 'a key of a Promise';
}

# A `Map` subclass names itself where it refuses a store.
{
    class M is Map { }
    my $m = M.new((a => 1));
    throws-like { $m<a> = 2 }, Exception,
        message => "Cannot change key 'a' in an immutable M", 'changing a key';
    throws-like { $m<b> = 2 }, Exception,
        message => "Cannot add key 'b' to an immutable M", 'adding a key';
    throws-like { M.new<a> = 2 }, Exception,
        message => "Cannot add key 'a' to an immutable M", 'through an expression';
    my @a = $m,;
    throws-like { @a[0]<a> = 2 }, Exception,
        message => "Cannot change key 'a' in an immutable M", 'through an element';
    is $m<a>, 1, '... and nothing changed';
    my $plain = Map.new((a => 1));
    throws-like { $plain<a> = 2 }, Exception,
        message => "Cannot change key 'a' in an immutable Map", 'a plain Map';
    class H is Hash { }
    my @h = H.new,;
    @h[0]<a> = 2;
    is @h[0]<a>, 2, 'a Hash subclass takes the store';
}
