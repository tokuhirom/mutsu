use v6;
use Test;

# `self` is the object itself, which a list assignment spreads, and `my $x = self; $x`
# one item, in a class that is a List or does Iterable, on every call.

plan 6;

class L is List { method me { my $x = self; $x }; method bare { self }; method late { my $n = 1; $n++; self }; }
class I does Iterable { method iterator { (1, 2, 3).iterator }; method me { my $x = self; $x }; method bare { self } }

sub times(&a) { my %n; for 1..600 { my @r = a(); %n{@r.elems}++ }; %n.keys.sort.join(" ") }

my $l = L.new(1, 2, 3);
my $i = I.new;
my %count;
for ^600 {
    my @a = $l.me;   %count<list>{@a.elems}++;
    my @b = $i.me;   %count<iterable>{@b.elems}++;
    my @c = $i.bare; %count<bare>{@c.elems}++;
    my @d = $l.bare; %count<list-bare>{@d.elems}++;
}
is-deeply %count<list>.keys.sort.List, ('1',), 'a List subclass in a variable is one item';
is-deeply %count<iterable>.keys.sort.List, ('1',), 'so is an Iterable class';
is-deeply %count<bare>.keys.sort.List, ('3',), 'a bare Iterable is spread';
is-deeply %count<list-bare>.keys.sort.List, ('3',), 'and a bare List subclass';
is times({ $l.late }), '3', 'after other statements';
sub through($o) { $o.bare }
is times({ through($l) }), '3', 'a method called on a parameter';
