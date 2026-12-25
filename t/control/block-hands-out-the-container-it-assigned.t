use v6;
use Test;

# A block whose last statement assigns answers the container it assigned to
# (#23930).

plan 12;

class K { }
sub kind($v is raw) { $v.VAR.^name }

my %c; my $z; my @a;
my &f = -> { %c<a> //= K.new };
is kind(f()), 'Scalar', '`//=` to a hash element';
is kind(f()), 'Scalar', '... that is defined already';
my &g = { %c<b> = 3 };
is kind(g()), 'Scalar', '`=` to a hash element';
my &h = { $z = 3 };
is kind(h()), 'Scalar', '`=` to a variable';
my \r = h();
r = 5;
is $z, 5, '... which can be stored through';
my &i = { @a[0] ||= 3 };
i() = 9;
is @a, '9', '`||=` to an array element';
my &n = { %c<x><y> //= 3 };
n() = 7;
is %c<x><y>, 7, 'a nested element';

my $s = h();
$z = 9;
is $s, 3, 'an assignment from the call copies the value';
my @l = h(), 1;
$z = 9;
is @l, '3 1', '... so does an array';
is (1, 2, 3).map({ $z += $_ }).sum, 9 * 3 + 1 + 3 + 6, 'in a map';
sub plain { $z = 3 }
is kind(plain()), 'Int', 'a routine still answers the value';
my &e = -> $k, $v { %c{$k} = $v };
my @r = e('q', 3), e('q', 4);
is @r[1], 4, 'a computed key';
