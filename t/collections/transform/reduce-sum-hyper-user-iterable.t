use Test;

# A user class that does `Iterable` is the list it iterates under the
# single-argument rule: reductions and `sum` fold over its elements, and the
# hyper operators distribute over it per rakudo's `HYPER` candidates (a
# `Positional` side always, an `Iterable`-only side against another list).
# Reductions, `sum` and hyper used to read such an instance as one number
# (Dan's `Series`, #21443).

plan 22;

class C does Iterable {
    method iterator { (1, 2, 3).iterator }
    method list     { (1, 2, 3).list }
    method Numeric  { 3 }
}

role DS does Positional does Iterable {
    has @.data;
    method elems { @!data.elems }
    method AT-POS($p) { @!data[$p] }
    method iterator { @!data.iterator }
    method list { @!data.list }
    method Numeric { @!data.Numeric }
}

my \s = C.new;
is ([+] s), 6, '[+] folds over an Iterable instance';
is ([*] s), 6, '[*] folds over an Iterable instance';
is ([max] s), 3, '[max] folds over an Iterable instance';
is ([+] C.new), 6, '[+] over a fresh instance term';
my $x = C.new;
is ([+] $x), 3, 'a $-variable operand is one item, read through Numeric';
is (sum s), 6, 'sum of a lone Iterable instance folds over it';
is (sum $x), 6, 'sum reads a $-variable instance through .sum too';
is (sum C.new, 1), 4, 'with several arguments each instance is one addend';
class N { method Numeric { 7 } }
is (sum N.new), 7, 'a lone non-Iterable object is summed through its Numeric';

my \d = DS.new(data => [5, 5, 5]);
is ([+] d), 15, '[+] over a punned Positional+Iterable role';
is (d >>+>> 2).List, (7, 7, 7), 'a Positional instance distributes against a scalar';
is (2 <<+<< d).List, (7, 7, 7), '... on either side';
is (d >>+<< d).List, (10, 10, 10), 'two Positional instances zip';

is (s >>+<< s).List, (2, 4, 6), 'two Iterable instances zip';
is (s >>+<< (1, 1, 1)).List, (2, 3, 4), 'an Iterable instance zips with a list';
is ((10, 20, 30) >>+<< s).List, (11, 22, 33), '... on either side';
is (s >>+>> (1,)).List, (2, 3, 4), 'a one-element list dwims against it';
is (C.new >>+>> 1), 4, 'an Iterable-only instance against a scalar is one item';
is (1 <<+<< C.new), 4, '... on either side';

class P does Positional does Iterable {
    method iterator { (1, 2, 3).iterator }
    method elems { 3 }
    method AT-POS($i) { $i + 1 }
    method Numeric { 3 }
}
is (P.new >>+>> 1).List, (2, 3, 4), 'a Positional class distributes against a scalar';
is (1 <<+<< P.new).List, (2, 3, 4), '... on either side';
is (P.new >>+<< P.new).List, (2, 4, 6), 'two Positional instances zip element-wise';
