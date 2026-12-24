use v6;
use Test;

# `call() OP= v`, `call()++`, `call() .= m` and `call() ~~ s///` run the call
# once and change the container it returned (#23584).

plan 26;

my $n = 0;
my $v = 5;
my @a = 5, 6;
my %h = a => 1;
sub scalar-of() is rw { $n++; $v }
sub array-of() is rw { $n++; @a }
sub hash-of() is rw { $n++; %h }

sub runs(&code) { $n = 0; code(); $n }

is runs({ scalar-of() += 3 }), 1, '+= runs the routine once';
is $v, 8, '... and stores';
is runs({ scalar-of()++ }), 1, 'postfix ++ runs the routine once';
is runs({ --scalar-of() }), 1, 'prefix -- runs the routine once';
is $v, 8, '... and both store';
is runs({ scalar-of() //= 3 }), 1, '//= runs the routine once';
is $v, 8, '... and keeps a defined value';
is runs({ (scalar-of() += 3) *= 2 }), 1, 'a chained assignment runs it once';
is $v, 22, '... and stores twice';

is runs({ array-of()[0] += 3 }), 1, 'an element += runs the routine once';
is runs({ array-of()[1]++ }), 1, 'an element ++ runs the routine once';
is runs({ array-of()[1] .= succ }), 1, 'an element .= runs the routine once';
is-deeply @a, [8, 8], '... and the elements changed';
is runs({ hash-of()<a> += 1 }), 1, 'a hash element += runs the routine once';
is %h<a>, 2, '... and stores';

class C {
    has $.x is rw = 'abc';
    method m() is rw { $n++; $!x }
}
my $o = C.new;
is runs({ $o.m ~= 'd' }), 1, '~= on a method call runs it once';
is runs({ $o.m .= uc }), 1, '.= on a method call runs it once';
is $o.x, 'ABCD', '... and both store';
is runs({ $o.m ~~ s/B/x/ }), 1, 's/// on a method call runs it once';
is runs({ $o.m ~~ tr/C/y/ }), 1, 'tr/// on a method call runs it once';
is $o.x, 'AxyD', '... and both store';

$v = 5;
is runs({ scalar-of() += do { $v = 10; 1 } }), 1, 'the operand may write the container';
is $v, 11, '... and its write is seen';

my $x = 3;
$($x) += 1;
$($x)++;
is $x, 5, 'the item contextualizer names the same container';

throws-like { sub f { 5 }; f() += 1 }, X::Assignment::RO, 'a value is refused';
throws-like { Int += 1 }, Exception, message => /'type object'/, 'a type object is refused';
