use Test;

plan 3;

class P {
    has $.n = 5;
    method !d { $!n }
    method pair($a, $b) { ($a, $b)>>!d }
    method split($a, $b) { my ($x, $y) = ($a, $b)>>!d; "$x/$y" }
}
my $p = P.new;
is-deeply P.pair($p, P.new(:6n)), (5, 6), 'one answer for each element';
is P.split($p, P.new(:6n)), '5/6', 'the answers are taken apart';
is P.pair($p, $p).elems, 2, 'as many as there are elements';
