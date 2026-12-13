use Test;

# `Scalar.of` and `Scalar.name` on a reflected container (`$x.VAR`) are
# method-table rows (ADR-21132 slice 5): a direct call, a quoted method name
# and `.^find_method` all answer the cell's own `of` and `name`.

plan 10;

my Int $x;
is $x.VAR.of.^name, 'Int', '.VAR.of is the declared type';
is $x.VAR.name, '$x', '.VAR.name is the declared name';

my $of = 'of';
my $name = 'name';
is $x.VAR."$of"().^name, 'Int', 'a quoted .of reaches the row';
is $x.VAR."$name"(), '$x', 'a quoted .name reaches the row';

is $x.VAR.^find_method('of')($x.VAR).^name, 'Int',
    '.^find_method("of") answers the type object';
is $x.VAR.^find_method('name')($x.VAR), '$x', '.^find_method("name") answers the name';

my $plain;
is $plain.VAR.of.^name, 'Mu', 'an unconstrained scalar is of Mu';

my @a = (my Str $s,);
is @a[0].VAR.of.^name, 'Mu', 'an element cell has its own of, not its value\'s';

my %h = a => 1;
is %h<a>.VAR.name, '%h', 'a hash element cell is named after its hash';

sub r(\q) is raw { q }
my $q = 3;
is r($q).VAR.name, '$q', 'a returned container keeps its variable\'s name';
