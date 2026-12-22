use Test;

# #22962, part 3: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 16;

subset S:ver<1> of Int;
ok 3 ~~ S, 'subset with a :ver adverb on its name';
enum E:ver<1> <ea eb>;
is eb.value, 1, 'enum with a :ver adverb on its name';
my $c = anon class Q:ver<2> { method m { 4 } };
is $c.m, 4, 'anon class with a :ver adverb on its name';
module ::N { our sub g { 9 } }
is N::g(), 9, 'module ::N declares N';

our $ov = 3;
is $::ov, 3, '$::x names $x';
sub f { 7 }
is &::f(), 7, '&::f names &f';

sub infix:<♥>($a, $b) { $a ~ $b }
my $y = 1;
is ($y ♥= 2), '12', 'a user infix compound assignment as an expression';
$y = 1;
$y Z♥= 4;
is $y, '14', 'Z over a user infix compound assignment';

is-deeply (eager { 1, 2 }), (1, 2), 'eager { } runs its block';
ok ({ $_ } ~~ Callable), 'a block as the left operand of ~~';
is ({ $_ } => 1).key.^name, 'Block', 'a block as the left operand of =>';

class K { has $.v is rw() }
my $k = K.new(v => 1);
$k.v = 5;
is $k.v, 5, 'is rw() with an empty argument list';
class C1 { has $.a is required(‘because’) }
throws-like { C1.new }, X::Attribute::Required, why => 'because',
    'is required with curly quotes';
class C2 { has $.a is required(q{because}) }
throws-like { C2.new }, X::Attribute::Required, why => 'because',
    'is required with q{}';
class C3 { has $.a is required("a" ~ "b") }
throws-like { C3.new }, X::Attribute::Required, why => 'ab',
    'is required with a constant expression';
sub d($a) is DEPRECATED( "x" ) { $a }
is d(5), 5, 'is DEPRECATED with spaces in its argument list';
