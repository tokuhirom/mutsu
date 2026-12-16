# A call through a `&code` binding that holds a program-scope routine
# (`my &h = &g; h($x)`, a `&cb` parameter) takes the light call lane (#9912).
# Every shape that lane must leave to the general path answers as before.
use Test;

plan 16;

sub g($x) { $x + 1 }
my &h = &g;
my $s = 0;
$s = h($_) for ^10;
is $s, 10, 'a my &h bound to a sub, called in a loop';

sub apply(&cb, $v) { cb($v) }
is apply(&g, 41), 42, 'a &cb parameter';

is-deeply (^3).map({ h($_) }).List, (1, 2, 3), 'a captured &h called from a block';

sub w($x) { $x * 2 }
my &ww = &w;
&w.wrap(-> $x { callsame() + 100 });
is ww(1), 102, 'a wrapped routine runs its wrapper';

multi m(Int $x) { 'int' }
multi m(Str $x) { 'str' }
my &mm = &m;
is mm(1) ~ mm('a'), 'intstr', 'a multi dispatches on each call';

sub typed(Int $x) { $x }
my &t = &typed;
throws-like { t('no') }, X::TypeCheck::Binding::Parameter, 'a binding failure keeps its type';

sub opt($a, $b = 5) { $a + $b }
my &o = &opt;
is o(1), 6, 'an omitted optional positional takes its default';
is o(1, 2), 3, 'a supplied optional positional';

sub nm($a, :$k = 3) { $a + $k }
my &n = &nm;
is n(1), 4, 'a named parameter left out';
is n(1, :k(10)), 11, 'a named argument';

sub r($x is rw) { $x++ }
my &rr = &r;
my $v = 1;
rr($v);
is $v, 2, 'an is rw parameter writes the caller variable';

sub z() { 42 }
my &zz = &z;
is zz(), 42, 'a zero-argument call';

my &h2 = &g;
&h2 = &w;
is h2(5), 110, 'a reassigned &h2 calls the new routine';

sub rett($x --> Int) { $x }
my &rt = &rett;
is rt(3), 3, 'a routine with a return type';

my $count = 0;
sub bump() { $count++ }
my &b = &bump;
b() for ^5;
is $count, 5, 'a routine writing an outer variable';

sub two($a, $b) { "$a-$b" }
my &tw = &two;
my @pair = 1, 2;
is tw(|@pair), '1-2', 'a |slip argument is spread';
