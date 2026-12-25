use Test;

# An operand is passed as its container, so a write made by a later operand of
# the same call or operator shows in it: accessor calls, short-circuit
# operators, `do { $x }`, declarations and sigilless names (#23342; #23322 has
# the plain variables). Expected values are rakudo's.

plan 34;

sub p($a, $b) { "$a $b" }
sub ints(Int $a, Str $b) { "$a $b" }
sub writes($a is rw, $b) { $a = 5; $b }
class C {
    has $.v is rw;
    has $.w = 1;
    method bump { $!v++; $!v }
    method set($n) { $!w = $n }
    method two($a, $b) { "$a $b" }
}
sub c { C.new(v => 2) }

{ my $c = c; is p($c.v, ($c.v = 7)), '7 7', 'an accessor and its assignment' }
{ my $c = c; is p($c.v, $c.bump), '3 3', 'a method that writes the attribute' }
{ my $c = c; is p($c.w, $c.set(9)), '1 9', 'a read-only accessor answers a value' }
{ my $c = c; is p($c.v, $c.v++), '3 2', '++ on the accessor' }
{ my $c = c; is p($c.v, $c.v += 5), '7 7', '+= on the accessor' }
{ my $c = c; is ints($c.v, ($c.v = 7).Str), '7 7', 'a typed parameter' }
{ my $c = c; writes($c.v, ($c.v = 7)); is $c.v, 5, 'an `is rw` parameter' }
{ my $c = c; is $c.two($c.v, ($c.v = 7)), '7 7', 'a method argument' }
{ my $c = c; my &f = -> $a, $b { "$a $b" }; is f($c.v, ($c.v = 7)), '7 7', 'a code variable' }
{ my $c = c; is sprintf('%s %s', $c.v, ($c.v = 7)), '7 7', 'a built-in routine' }
{ my $c = c; is $c.v + ($c.v = 7), 14, '+' }
{ my $c = c; is $c.v ~ ($c.v = 7), '77', '~' }
{ my $c = c; nok $c.v < ($c.v = 7), '<' }
{ my $c = c; is ($c.v max ($c.v = 1)), 1, 'max' }
{ my $c = c; is-deeply ($c.v => ($c.v = 7)).value, 7, '=>' }
{ my $c = c; is ($c.v, ($c.v = 7)).Str, '7 7', 'a list' }
{
    my $c = c;
    my $list = [$c.v, ($c.v = 7)];
    is-deeply $list, [7, 7], 'an array composer';
    $c.v = 1;
    is-deeply $list, [7, 7], 'whose elements are no containers of the attribute';
}
class E {
    has $.v is rw = 2;
    method twigil { p($.v, ($!v = 7)) }
    method on-self { p(self.v, ($!v = 7)) }
}
is E.new.twigil, '7 7', '$.v and $!v';
is E.new.on-self, '7 7', 'self.v and $!v';

{ my $x = 1; is p(($x || 3), ($x = 2)), '2 2', '||' }
{ my $x = 0; is p(($x || 3), ($x = 2)), '3 2', '|| that answers its right side' }
{ my $x = 1; is p(($x // 3), ($x = 2)), '2 2', '//' }
{ my $x = 1; is p((1 && $x), ($x = 2)), '2 2', '&&' }
{ my $x = 1; is p(($x or 3), ($x = 2)), '2 2', 'or' }
{ my $x = 1; is ($x || 3) + ($x = 2), 4, 'an operator over ||' }
{ my $x = 1; is $x.&{ $_ } + 0, 1, 'a plain read stays' }
{ my $c = c; is p(($c.v // 3), ($c.v = 7)), '7 7', '// over an accessor' }
{ my $x = 1; is p(do { $x }, ($x = 2)), '2 2', 'do { $x }' }
{ my $x = 1; is p((my $y := $x), ($x = 2)), '2 2', '(my $y := $x)' }
{ my $x = 1; is p((my $y = $x), ($y = 2)), '2 2', '(my $y = $x)' }
{ my $x = 1; my \y = $x; is p(y, ($x = 2)), '2 2', 'a sigilless name bound to a variable' }
{ my \w = 5; my $x; is p(w, ($x = 2)), '5 2', 'and one bound to a value' }
{ my $x = 1; my $f = sub ($a, $b) { "$a $b" }; is $f($x, ($x = 2)), '2 2', 'a call through a scalar' }
