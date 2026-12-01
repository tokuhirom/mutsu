use Test;

plan 10;

class ReadonlyList is List { }

my $values = ReadonlyList.new(1, 2);
my $values-item-type;
for $values.values { $values-item-type = $_.VAR.^name; last }
is $values-item-type, 'Int', '.values hands out immutable items';
try { $_++ for $values.values }
is $!.^name, 'X::Multi::NoMatch', '.values rejects a write to its loop topic';
is $values.gist, '(1 2)', '.values leaves the List unchanged';

my $reverse = ReadonlyList.new(1, 2);
my $reverse-item-type;
for $reverse.reverse { $reverse-item-type = $_.VAR.^name; last }
is $reverse-item-type, 'Int', '.reverse hands out immutable items';
try { $_++ for $reverse.reverse }
is $!.^name, 'X::Multi::NoMatch', '.reverse rejects a write to its loop topic';
is $reverse.gist, '(1 2)', '.reverse leaves the List unchanged';

my $sort = ReadonlyList.new(1, 2);
my $sort-item-type;
for $sort.sort { $sort-item-type = $_.VAR.^name; last }
is $sort-item-type, 'Int', '.sort hands out immutable items';
try { $_++ for $sort.sort }
is $!.^name, 'X::Multi::NoMatch', '.sort rejects a write to its loop topic';
is $sort.gist, '(1 2)', '.sort leaves the List unchanged';

class MutableArray is Array { }
my $array = MutableArray.new(1, 2);
$_++ for $array.values;
is-deeply $array.List, (2, 3), 'an Array subclass still hands out writable elements';
