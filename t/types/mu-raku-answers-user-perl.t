use Test;

# Rakudo's `Mu.raku` answers a user `perl`: a class or role that declares only
# `perl` renders through it under `.raku`, the default `.gist` and as a nested
# attribute value (#21305). A user `raku` is more specific and wins.

plan 14;

class P { method perl { "pp" } }
class Holder { has $.a }

is P.new.raku, 'pp', '.raku of an instance answers its user perl';
is P.new.gist, 'pp', 'the default .gist renders through it';
is [P.new].raku, '[pp]', 'an array element renders through it';
is (a => P.new).raku, ':a(pp)', 'a Pair value renders through it';
is Holder.new(a => P.new).raku, 'Holder.new(a => pp)', 'a nested attribute value renders through it';
is P.raku, 'pp', '.raku of the type object answers its user perl';
is P.gist, '(P)', 'the type object keeps its own .gist';

class Both { method raku { 'BR' }; method perl { 'BP' } }
is Both.new.raku, 'BR', 'a user raku wins over a user perl';
is Both.new.perl, 'BP', 'and .perl stays the user perl';

class Derived is P { method raku { 'DR' } }
is Derived.new.raku, 'DR', 'a subclass raku wins over an inherited perl';
is Derived.raku, 'DR', 'for its type object too';

role R { method perl { 'RP' } }
class Q does R {}
is Q.new.raku, 'RP', 'a perl composed from a role answers .raku';

my $t := Metamodel::ClassHOW.new_type(name => 'MOPPerl');
$t.HOW.add_method($t, 'perl', method { 'MP' });
$t.HOW.compose($t);
is Holder.new(a => $t.new).raku, 'Holder.new(a => MP)', 'a perl added through the MOP answers too';

class Plain { has $.x = 1 }
is Plain.new.raku, 'Plain.new(x => 1)', 'a class with no perl keeps the default rendering';
