use Test;

# An object's own subscript store protocol (ASSIGN-POS/ASSIGN-KEY/BIND-KEY)
# runs through the compiled method resolver (#20195): multi candidates,
# inherited methods, a role mixed onto a Hash with `nextsame`, and the
# assignment's value being what the method returns.

plan 9;

class Store {
    has %.seen;
    multi method ASSIGN-KEY(Str $k, $v) { %!seen{$k} = "str:$v"; $v }
    multi method ASSIGN-KEY(Int $k, $v) { %!seen{~$k} = "int:$v"; $v }
    method AT-KEY($k) { %!seen{$k} }
}
my $s = Store.new;
$s<a> = 1;
$s{2} = 3;
is $s.seen<a>, 'str:1', 'multi ASSIGN-KEY picks the Str candidate';
is $s.seen<2>, 'int:3', 'multi ASSIGN-KEY picks the Int candidate';

class Base { has @.log; method ASSIGN-POS($i, $v) { @!log.push("$i=$v"); $v } }
class Child is Base { }
my $c = Child.new;
$c[4] = 'x';
is $c.log.join(','), '4=x', 'an inherited ASSIGN-POS runs';

class Pairs { method ASSIGN-POS($i, $v) { ($i, $v) } }
my $p = Pairs.new;
my $r = ($p[0] = 9);
is $r.raku, '$(0, 9)', "the assignment's value is ASSIGN-POS's return value";

role Upper { method ASSIGN-KEY($k, $v) { nextwith($k.uc, $v) } }
my %h does Upper;
%h<abc> = 1;
is %h.keys.join, 'ABC', 'a role ASSIGN-KEY on a Hash reaches the Hash through nextwith';

class Binder {
    has %.b;
    method BIND-KEY($k, \v) { %!b{$k} := v }
    method AT-KEY($k) { %!b{$k} }
}
my $bd = Binder.new;
my $var = 1;
$bd<x> := $var;
$var = 2;
is $bd.b<x>, 2, 'BIND-KEY receives the container';

class Inner { has %.h; method ASSIGN-KEY($k, $v) { %!h{$k} = $v * 10 } }
class Outer { has $.in = Inner.new; method AT-POS($i) { $!in } }
my $o = Outer.new;
$o[0]<k> = 4;
is $o.in.h<k>, 40, 'a chained store reaches the inner ASSIGN-KEY';

my $set = SetHash.new;
sub holder() { $set }
holder(){'e'} = True;
ok $set<e>, 'a QuantHash reached through an expression takes ASSIGN-KEY';

class Pos { has @.got; method ASSIGN-POS($i, $v) { @!got.push($i.^name); $v } }
my $pos = Pos.new;
$pos[2.9] = 1;
is $pos.got.join, 'Int', 'ASSIGN-POS receives the index as an Int';
