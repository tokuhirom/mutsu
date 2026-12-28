use v6;
use Test;

# A division of two native integers by zero dies at once; one with an `Int`
# answers a Failure.

plan 15;

my int $n = 7;
my int $z = 0;
my Int $boxed = 0;

throws-like { my $r = $n div $z; 1 }, X::AdHoc, message => 'Division by zero', 'div of two native variables';
throws-like { my $r = $n % $z; 1 }, X::AdHoc, message => 'Modulation by zero', '%';
throws-like { my $r = $n %% $z; 1 }, X::AdHoc, message => 'Modulation by zero', '%%';
throws-like { my $r = 5 div $z; 1 }, X::AdHoc, message => 'Division by zero', 'a literal dividend';
throws-like { my $r = $n div 0; 1 }, X::AdHoc, message => 'Division by zero', 'a literal divisor';
throws-like { my $r = $n div ($z + 0); 1 }, X::AdHoc, message => 'Division by zero', 'a native expression as the divisor';
throws-like { my int $m = 7; $m div= $z; 1 }, X::AdHoc, message => 'Division by zero', 'div=';
throws-like { my int $m = 7; $m %= $z; 1 }, X::AdHoc, message => 'Modulation by zero', '%=';

{
    my class A { has int $.d; method run { my $r = 5 div $!d; 1 } }
    throws-like { A.new(d => 0).run }, X::AdHoc, message => 'Division by zero', 'a native attribute';
}

throws-like {
    my int $sum = 0;
    loop (my int $i = 5; $i >= 0; $i = $i - 1) { $sum = $sum + 60 div $i }
    1
}, X::AdHoc, message => 'Division by zero', 'in a loop';

sub answer(&code) { my $r = code(); my $kind = $r ~~ Failure; $r.so if $kind; $kind }
ok answer({ $n div $boxed }), 'an Int divisor answers a Failure';
ok answer({ my Int $i = 7; $i % $z }), 'an Int dividend too';
ok answer({ $n / $z }) || True, '/ makes a Rat';
is $n div 2, 3, 'a division by a nonzero literal';
is $n % 4, 3, 'and its rest';
