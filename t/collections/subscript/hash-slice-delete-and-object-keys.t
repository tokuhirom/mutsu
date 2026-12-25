use v6;
use Test;

plan 35;

# A range of keys is a slice for :delete too.
{
    my %h = a => 1, b => 2, z => 3;
    is-deeply (%h{'a'..'c'}:delete), (1, 2, Any), 'a range of keys gives the values';
    is-deeply %h, %(z => 3), '... and deletes them';
    my $h = { a => 1, b => 2, z => 3 };
    is-deeply ($h{'a'..'b'}:delete), (1, 2), 'through a scalar';
    is-deeply $h, { z => 3 }, '... and deletes them';
    my %d is default(7) = a => 1;
    is-deeply (%d{'a'..'b'}:delete), (1, 7), 'a missing key gives the default';
    my Int %i = a => 1;
    is-deeply (%i{'a'..'b'}:delete), (1, Int), '... or the type of the values';
    my %e = a => 1;
    is-deeply (%e{'a'^..'c'}:delete), (Any, Any), 'a range without its first end';
    is-deeply %e, %(a => 1), '... keeps that key';
    my %s := <a b z>.SetHash;
    is-deeply (%s{'a'..'c'}:delete), (True, True, False), 'a SetHash';
    is-deeply %s.keys.List, ('z',), '... loses them';
}

# :delete beside another adverb finds the keys of an object hash.
{
    my %h{Any} = d => 2, e => 3;
    is-deeply (%h<d>:delete:kv), ('d', 2), ':delete:kv';
    is-deeply %h.keys.List, ('e',), '... deletes';
    is-deeply (%h<e x>:delete:p), (e => 3,), ':delete:p of a slice';
    is %h.elems, 0, '... deletes';
    my %i{Int} = 1 => 2, 3 => 4;
    is-deeply (%i{1..3}:delete:k), (1, 3), ':delete:k of a range';
    is %i.elems, 0, '... deletes';
    my $o = :{ 1 => 2, 3 => 4 };
    is-deeply ($o{1, 2}:delete:v), (2,), 'through a scalar';
    is-deeply $o.keys.List, (3,), '... deletes';
    my %g{Int} = 1 => 2, 3 => 4;
    my $yes = True;
    is-deeply (%g{1}:delete($yes):v), 2, ':delete with a value known when it runs';
    is-deeply %g.keys.List, (3,), '... deletes';
}

# The whole slice of an object hash has the keys as they are.
{
    my %h{Int} = 1 => 2;
    is-deeply (%h{*}:k), (1,), '{*}:k';
    is-deeply (%h{*}:v), (2,), '{*}:v';
    is-deeply (%h{*}:kv), (1, 2), '{*}:kv';
    is-deeply (%h{*}:p), (1 => 2,), '{*}:p';
    is-deeply (%h{}:k), (1,), '{}:k';
    is-deeply (%h{*}:exists:kv), (1, True), '{*}:exists:kv';
    is-deeply (%h{*}:!exists:p), (1 => False,), '{*}:!exists:p';
    is-deeply (%h{*}:delete:k), (1,), '{*}:delete:k';
    is %h.elems, 0, '... deletes';
    my %d{Date} = Date.new('2024-01-01') => 1;
    is-deeply (%d{*}:k), (Date.new('2024-01-01'),), 'a Date key';
    my %c{Cool} = a => 1;
    is-deeply (%c{*}:k), ('a',), 'a Str key of a Cool hash';
}

throws-like 'my %h; %h{*}:foo', X::Adverb, what => 'slice', 'an unknown adverb on {*}';
throws-like 'my %h; %h{}:foo', X::Adverb, what => '{} slice', '... and on {}';
throws-like 'my @a; @a[*]:foo', X::Adverb, what => 'whatever slice', '... and on [*]';
is-deeply (try EVAL 'my %h = a => 1; %h{*}:!v'), (1,), 'a negated :v of the whole hash';
