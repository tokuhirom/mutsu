use Test;

# A method with a required named parameter (`:$a!`, `Int :$a!`) binds a call
# that supplies the key on the light frame (#22727). A call that omits it,
# or passes a value of the wrong type, still dies as before, however many
# times the call site has run.

plan 14;

class C {
    method o(Int $x, :$a!)           { $x + $a }
    method t(Int $x, Int :$a!)       { $x + $a }
    method d(Int :$a! where * > 0)   { $a }
    method m(:$a!, :$b = 10)         { $a + $b }
    multi method f(Int $x, :$a!)     { "Int $x $a" }
    multi method f(Str $x, :$a!)     { "Str $x $a" }
}

my $c = C.new;
my $sum = 0;
$sum += $c.o(1, :a(2)) for ^5;
is $sum, 15, 'untyped required named, repeated calls';
$sum = 0;
$sum += $c.t(1, :a(2)) for ^5;
is $sum, 15, 'typed required named, repeated calls';
my $v = 4;
is $c.t(1, :a($v)), 5, 'a variable passed as the required named argument';
is $c.m(:a(1)), 11, 'with an omitted optional named one';
is $c.m(:a(1), :b(2)), 3, 'with both supplied';
is $c.f(1, :a(2)), 'Int 1 2', 'multi candidate, Int';
is $c.f('x', :a(2)), 'Str x 2', 'multi candidate, Str';

for ^3 {
    $c.o(1, :a(2));
}
throws-like { $c.o(1) }, Exception, message => "Required named parameter 'a' not passed",
    'an omitted untyped required named argument dies after hot calls';
for ^3 {
    $c.t(1, :a(2));
}
throws-like { $c.t(1) }, Exception, message => "Required named parameter 'a' not passed",
    'an omitted typed required named argument dies after hot calls';
throws-like { $c.t(1, :a('x')) }, X::TypeCheck::Binding::Parameter,
    'a wrongly typed required named argument dies';
is $c.d(:a(3)), 3, 'a required named with a where clause';
throws-like { $c.d(:a(-1)) }, X::TypeCheck::Binding::Parameter, 'its where clause still applies';
dies-ok { $c.f(1) }, 'a multi with only required-named candidates dies when it is omitted';
my @r = (1..3).map({ $c.t($_, :a($_)) });
is @r.join(','), '2,4,6', 'calls from a map block';
