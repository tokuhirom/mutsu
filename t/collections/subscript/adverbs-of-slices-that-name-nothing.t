use v6;
use Test;

# An adverb behind `<>` reads every key; a nested part of a slice that names
# nothing, or finds nothing, leaves nothing; an undefined value is one place.

plan 31;

{
    my %h = a => 1;
    is-deeply %h<>:exists, (True,), '%h<>:exists';
    is-deeply %h<>:!exists, (False,), '%h<>:!exists';
    is-deeply %h<>:kv, ('a', 1), '%h<>:kv';
    is-deeply (%h<>:p).List, (a => 1,), '%h<>:p';
    is-deeply %h<>:exists:kv, ('a', True), '%h<>:exists:kv';
    is-deeply %h<>:delete, (1,), '%h<>:delete answers the values';
    is %h.elems, 0, '... and empties the hash';
}
{
    my $h = { a => { b => 2 } };
    is-deeply $h<a><>:exists, (True,), ':exists of an inner hash';
    is-deeply $h<a><>:delete, (2,), ':delete of an inner hash';
    is-deeply $h, { a => {} }, '... empties it';
    throws-like { $h<>:foo }, X::Adverb, 'an unknown adverb is refused';
}
{
    my @a = 5;
    is-deeply @a[(0, 1), (2, 3)]:kv, ((0, 5),), ':kv';
    is-deeply @a[(2, 3), 0]:p, (0 => 5,), ':p';
    is-deeply @a[(2, 3), 0]:k, (0,), ':k';
    is-deeply @a[((2, 3), (4, 5)), 0]:v, (5,), ':v of deeper parts';
    is-deeply @a[(2, 3), 0]:exists:kv, (0, True), ':exists:kv';
    is-deeply @a[(2, 3), 0]:!v, ((Any, Any), 5), ':!v keeps what is missing';
    is-deeply @a[(), 0]:exists, (True,), 'an empty part';
    is-deeply @a[(), 0], (5,), '... without an adverb';
    is-deeply @a[(2, 3), 0]:delete:p, (0 => 5,), ':delete:p';
}
{
    my $n;
    is-deeply $n[*]:exists, (False,), 'an undefined value: [*]:exists';
    is-deeply $n[0..*]:exists, (False,), '[0..*]:exists';
    is-deeply $n[1..*]:exists, (), '[1..*]:exists';
    is-deeply $n[*]:!v, (Any,), '[*]:!v';
    is-deeply $n[*]:!k, (0,), '[*]:!k';
    is-deeply $n[*]:p, (), '[*]:p';
    is-deeply $n[(0, 1), 2]:exists, ((False, False), False), 'nested parts';
    is-deeply ($n<a>:exists:p), (), 'a missing key: :exists:p';
    is-deeply ($n<a>:exists:kv), (), ':exists:kv';
    nok $n.defined, 'it stays undefined';
}
{
    my @a = 1, 2, 3;
    $_++ for @a[(), 1];
    is-deeply @a, [1, 3, 3], 'a loop that writes the elements of such a slice';
}
