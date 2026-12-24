use v6;
use Test;

# A routine that writes to the elements of its `@` parameter reaches the
# variables a slice argument was taken from; a routine that does not, or a
# native parameter, does not change what the argument hands over.

plan 15;

{
    sub bump(@p) { @p[0] = 9 }
    my @a = 1, 2, 3;
    bump(@a[0, 1]);
    is-deeply @a, [9, 2, 3], 'an element store through a slice argument';
    my %h = a => 1, b => 2;
    bump(%h<a b>);
    is %h<a>, 9, 'through a hash slice';
}

{
    sub sorted(@p is copy) { @p .= sort({ -$_ }); @p }
    my @a = 1, 2, 3;
    is-deeply sorted(@a[0, 1]).List, (2, 1), 'a copied parameter is its own array';
    is-deeply @a, [1, 2, 3], 'and leaves the source alone';
}

{
    class Swap { method swap(@p) { @p[0, 1] = @p[1, 0] } }
    my @a = 1, 2, 3;
    Swap.swap(@a[0, 2]);
    is-deeply @a, [3, 2, 1], 'a method that assigns a slice of its parameter';
}

{
    sub each(@p) { $_++ for @p }
    my @a = 1, 2, 3;
    each(@a[1, 2]);
    is-deeply @a, [1, 3, 4], 'a loop that writes its topic';
}

{
    multi b(int $x) { 'int' }
    multi b(Int $x) { 'Int' }
    my int $u = 3;
    my $v = 3;
    is b($u), 'int', 'a native variable';
    is b($u = 6), 'int', 'an assignment to a native variable is native';
    is b($u += 1), 'int', 'so is a compound assignment';
    is b($v = 6), 'Int', 'an assignment to an ordinary one is not';
}

{
    my @a = 'a', 0;
    await start { @a.tail++; @a.head = 'b' };
    is-deeply @a, ['b', 1], '.head and .tail are the elements in another thread too';
    my $x := @a.tail;
    $x = 5;
    is-deeply @a, ['b', 5], 'and once a thread has run';
}

{
    my @a = lazy 1..5;
    is-deeply @a[1..*].map(* + 1)[^3].List, (3, 4, 5), 'an endless range over a lazy array reads its tail';
    my @b = 1, 2;
    is-deeply @b[0..3].map(*.defined).List, (True, True, False, False), 'a finite range goes past the end';
    is-deeply @b[1..*].map(* + 1).List, (3,), 'an endless one stops there';
}
