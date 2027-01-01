unit module TypesInRoutines;

my $n = 'F';

sub file-n is export { $n }

sub class-default is export { my $n = 'O'; class K1 { has $.q = { $n }() }; K1.new.q }
sub role-default is export { my $n = 'O'; my role R1 { has $.q = { $n }() }; (1 but R1).q }
sub class-in-block is export { if 1 { my $n = 'B'; class K2 { has $.q = { $n }() }; K2.new.q } }
sub class-in-closure is export { my $n = 'O'; my &c = { class :: { has $.q = { $n }() } }; c().new.q }
sub default-writes is export { my $n = 'O'; class K3 { has $.q = { $n ~= 'x'; $n }() }; K3.new.q ~ $n }
sub file-default is export { class K4 { has $.q = { $n }() }; K4.new.q }
sub method-closure is export { my $n = 4; class K5 { method m { (1, 2).map({ $n }).join } }; K5.m }
sub method-default($n) is export { class K6 { method m($z = { $n }()) { $z } }; K6.m }

class Outer is export {
    has $.f = { $n }();
    method m { my $n = 'M'; class :: { has $.q = { $n }() }.new.q }
}

sub state-in-sub is export { state $n = 'T'; my sub in-it { { $n }() }; in-it() }
sub pointy-default is export { my $n = 'O'; (-> $z = { $n = '='; $n }() { $z })() ~ $n }
sub named-default is export { my $n = 'O'; (-> :$z = { $n }() { $z })() }
sub parameter-default($n) is export { (-> $z = { $n }() { $z })() }
sub sub-default is export {
    my $n = 'O';
    my sub in-it($z = { $n }()) { my sub deeper { { $n }() ~ $z }; deeper() }
    in-it()
}
