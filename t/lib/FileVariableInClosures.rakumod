unit module FileVariableInClosures;

my $n = 100;
my $u = 100;

sub n is export { $n }
sub reset-n is export { $n = 100 }

sub stepped is export { my &f = { $n++ }; f(); f(); $n }
sub read is export { my &f = { $n }; f() }
sub interpolated is export { my &f = { "x$n" }; f() }
sub assigned is export { my &f = { $n = 5 }; f(); $n }
sub added is export { my &f = { $n += 5 }; f(); $n }
sub mapped is export { (1, 2).map({ $n += $_ }).eager; $n }
sub a-sub is export { my &f = sub { $n++ }; f(); $n }
sub nested is export { my &f = { my &g = { $n++ }; g() }; f(); $n }
sub thrice is export { my &f = { my &g = { my &h = { $n += 2 }; h() }; g() }; f(); f(); $n }
sub looped is export { for 1..2 { my &f = { $n++ }; f() }; $n }
sub pointy is export { my &f = -> $a { $n += $a }; f(3); $n }
sub escaping is export { -> { $n++ } }
sub by-default($x = { $n++ }()) is export { $x }
sub handed(&c) is export { (1, 2).map({ c($n); $n++ }).eager; $n }
sub own is export { my $n = 7; my &f = { $n++ }; f(); $n }
sub parameter($n) is export { my &f = { $n }; f() }
sub inner-own is export {
    { my $n = 7; my &f = { $n++ }; f() }
    my &g = { $n++ };
    g();
    $n
}
sub lazily is export { lazy gather { take $n++; take $n++ } }
multi candidate(Int $) is export { (1, 2).map({ $n++ }).eager; $n }
class Maker is export { method m { (1, 2).map({ $n++ }).eager; $n } }

module Inner {
    my $n = 9;
    our sub stepped { my &f = { $n++ }; f(); $n }
    my $u = 9;
    our sub mapped { (1, 2).map({ $u++ }).eager; $u }
}
sub inner is export { Inner::stepped() }
sub inner-mapped is export { Inner::mapped() ~ " $u" }
