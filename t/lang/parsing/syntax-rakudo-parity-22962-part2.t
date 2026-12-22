use Test;

# #22962, part 2: constructs from the generated search that rakudo 2026.11
# parses and mutsu-syntax rejected. Expectations are rakudo's.

plan 32;

my @a = 1, 2;
my @b = 3, 1;
is-deeply (@a Z<=> @b).List, (Less, More), 'Z<=> zips any core infix';
is 1 R<=> 2, More, 'R<=>';
is-deeply (@a Z=~= @b).List, (False, False), 'Z=~= is not Z= followed by ~=';
is-deeply ((1, 2) R»+« (10, 20)).List, (11, 22), 'R over a hyper infix';
is-deeply ((1, 2) Z»+« (10, 20)).List, (11, 22), 'Z over a hyper infix';

is 1 [&&] 2, 2, '[&&] as an infix';
is-deeply 1 [..] 3, 1..3, '[..] as an infix';
is-deeply 1 [=>] 2, (1 => 2), '[=>] as an infix';
is 2 [×] 3, 6, '[×] as an infix';
ok 1 [≤] 2, '[≤] as an infix';
is 1 [»+«] 2, 3, '[»+«] as an infix';

my $m = 7;
$m [%]= 4;
is $m, 3, '[%]= is not a subscript';
sub g($a, $b) { $a * 10 + $b }
my $y = 1;
$y [&g]= 2;
is $y, 12, '[&g]= calls the routine as an infix';

my ($p, $q);
($p, $q) Z= 5, 6;
is "$p $q", '5 6', '(LIST) Z= assigns pairwise';
my ($r, $s);
($r, $s) X= 1, 2;
is "$r $s", '2 2', '(LIST) X= assigns every pair of the cross';

my $n = 5;
$n −= 2;
is $n, 3, '−= (U+2212)';
is +“42”, 42, 'prefix + on a curly-quoted string';
is-deeply (say-list 1 ... 3 ... 1), (1, 2, 3, 2, 1), 'a chained sequence as a listop argument';
sub say-list(*@x) { @x.List }

my @int;
for 1 -> Int { @int.push: 'int' }
is-deeply @int, ['int'], '-> Int { } (anonymous typed parameter)';
my @dflt;
for 5 -> \a = 1 { @dflt.push: a }
is-deeply @dflt, [5], '-> \a = 1 { }';
my $named = -> Int :a($b) { $b };
is $named(:a(3)), 3, '-> Int :a($b) { }';
my $semi = -> $a;; $b { $a + $b };
is $semi(1, 2), 3, '-> $a;; $b { }';
my @if;
if 1 -> $a, { @if.push: $a }
is-deeply @if, [1], 'if COND -> $a, { } (trailing comma)';

class HC { has $.a handles ['uc'] = 'x' }
is HC.new.uc, 'X', 'handles [LIST]';
class HQ { has $.a handles ‘lc’ = 'Q' }
is HQ.new.lc, 'q', 'handles ‘NAME’';

sub infix:<foo>($a, $b) { $a ~ $b }
is 1 Sfoo 2, '12', 'S over a declared word infix';

role R[::T] { has T:D $.x = T.new; method t { $!x } }
class K does R[Int] { }
is K.new.t, 0, 'a role type capture as a :D attribute type';

is (INIT { 1 } andthen 2), 2, 'a phaser block as an infix operand';
my $re = react 1;
nok $re.defined, 'react EXPR in term position';
lives-ok { react { 1 } for 1 }, 'react { } for LIST';

my @c = 1, 2;
@c X[+=] 1;
is-deeply @c, [2, 3], 'X[+=] still mutates in place';
my $c .. 2;
pass 'my $c .. 2 parses';
