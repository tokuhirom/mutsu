use Test;

# Assigning Nil through a user `is rw` accessor that returns an Array/Hash
# element resets the element to its container's default, as a direct store
# does: an element is a Scalar, which cannot hold Nil (#20946).

plan 14;

class C { has %!e; multi method AT-KEY(::?CLASS:D: $k) is rw { %!e{$k} } }
my $c = C.new;
$c<y> = Nil;
is $c<y>.raku, 'Any', 'AT-KEY: Nil into a fresh key';
$c<y> = 1;
$c<y> = Nil;
is $c<y>.raku, 'Any', 'AT-KEY: Nil over an existing value';
$c<x y> = 5;
is $c<x>, 5, 'slice: the first element gets the value';
is $c<y>.raku, 'Any', 'slice: an element past the right side resets';

class Dflt { has %!e is default(4); multi method AT-KEY(::?CLASS:D: $k) is rw { %!e{$k} } }
my $d = Dflt.new;
$d<y> = 1;
$d<y> = Nil;
is $d<y>, 4, 'is default(...) hash attribute';
$d<x y> = 5;
is $d<y>, 4, 'is default(...) through a slice';

class Typed { has Int %!e is default(7); multi method AT-KEY(::?CLASS:D: $k) is rw { %!e{$k} } }
my $t = Typed.new;
$t<z> = Nil;
is $t<z>, 7, 'typed hash with a default';

class P { has Int @!e; multi method AT-POS(::?CLASS:D: $i) is rw { @!e[$i] } }
my $p = P.new;
$p[0] = Nil;
is $p[0].raku, 'Int', 'AT-POS: typed array element resets to its type';
$p[0] = 3;
$p[0] = Nil;
is $p[0].raku, 'Int', 'AT-POS: over an existing value';

class G { has %!e; method at($k) is rw { %!e{$k} } }
my $g = G.new;
$g.at('a') = Nil;
is $g.at('a').raku, 'Any', 'named rw method returning a hash element';

class GA { has @!e is default(9); method at($i) is rw { @!e[$i] } }
my $ga = GA.new;
$ga.at(1) = Nil;
is $ga.at(1), 9, 'named rw method returning an array element with a default';

my %plain;
sub f($k) is rw { %plain{$k} }
f('q') = Nil;
is %plain<q>.raku, 'Any', 'rw sub returning a hash element';

my $x is default(5);
my %bound;
%bound<a> := $x;
class B { method at($k) is rw { %bound{$k} } }
B.at('a') = Nil;
is $x, 5, 'an element bound to a variable resets to the variable\'s default';

my %h;
%h<y> = Nil;
is %h<y>.raku, 'Any', 'the direct store agrees';
