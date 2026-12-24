use Test;

# `list`, `minpairs` and `maxpairs` of a quant hash are written on `pairs`, so
# a class with its own `pairs` answers from it.

plan 8;

my class Fixed does Setty { multi method pairs { 42 } }
is Fixed.new.minpairs, 42, 'minpairs of a class that does Setty';
is Fixed.new.maxpairs, 42, 'maxpairs of a class that does Setty';

my class Counted is Bag { method pairs { (a => 1, b => 2) } }
is-deeply Counted.new('z').minpairs.List, (a => 1,), 'minpairs of a Bag subclass';
is-deeply Counted.new('z').maxpairs.List, (b => 2,), 'maxpairs of a Bag subclass';
is-deeply Counted.new('z').list.List, (a => 1, b => 2), 'list of a Bag subclass';

my class Listed is Set { method pairs { (a => 1, b => 2) } }
is-deeply Listed.new('z').maxpairs.List, (a => 1, b => 2), 'maxpairs of a Set subclass';
is-deeply Listed.new('z').list.List, (a => 1, b => 2), 'list of a Set subclass';
is Listed.new('z').kv.List, ('z', True), 'kv reads the elements';
