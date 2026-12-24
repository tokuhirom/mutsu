use Test;

plan 16;

# What a slip passes as a named argument, a reduction ignores (#23470).
my %h = a => 1, b => 2;
is ([+] 1, |%h), 1, 'the pairs of a hash';
is ([+] |%h), 0, 'a hash alone';
is-deeply ([,] |%h), (), 'with [,]';
is-deeply ([,] 3, |%h, 4), (3, 4), 'between values';
is ([+] 1, |(a => 2), 3), 4, 'a pair';
is-deeply ([,] |:a), (), 'a colon pair';
my $pair = a => 1;
is-deeply ([,] |$pair), (), 'a pair in a variable';
my $hash = { a => 1 };
is-deeply ([,] 3, |$hash), (3,), 'a hash in a variable';
my $capture = \(1, 2, :k(3));
is ([+] |$capture), 3, 'the named part of a capture';
is ([~] |('ab' ~~ /(.) $<x>=(.)/)), 'a', 'and of a match';
is-deeply ([\+] 1, |%h, 5).List, (1, 6), 'a triangle reduction';
is-deeply ([Z] (1, 2), |%h, (3, 4)).List, ((1, 3), (2, 4)), 'a zip';

my @pairs = a => 1, b => 2;
is-deeply ([,] |@pairs), (:a(1), :b(2)), 'the pairs of an array are values';
is ([,] |%h.pairs).elems, 2, 'so are those of a list';
is ([,] |%h.kv).elems, 4, 'and a list of keys and values';
is-deeply ([,] 1, |[2, 3]), (1, 2, 3), 'an array literal';
