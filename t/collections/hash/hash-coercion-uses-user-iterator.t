use Test;

# `Any.hash` is `my % = self`: it fills the hash from the object's own
# `iterator`, so a class that declares one gets its pairs back.

plan 4;

class PairBag does Associative does Iterable {
    method iterator { (a => 1, b => 2).iterator }
}

my $bag = PairBag.new;
is-deeply $bag.hash, {a => 1, b => 2}, '.hash reads the user iterator';
is-deeply %$bag.keys.sort.List, <a b>, '%$x reads the user iterator';
given $bag { is-deeply %$_.values.sort.List, (1, 2), '%$_ inside given' }

class Plain { }
throws-like { Plain.new.hash }, Exception,
    'a class without an iterator still dies on the odd element';
