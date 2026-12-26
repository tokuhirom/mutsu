use Test;

# A named argument is its value's container, so it shows what a later argument
# writes there, as a positional argument does (#24506).

class C {
    has $.v is rw;
    method m(:$a, :$b) { "$a $b" }
    method r(:$a! is rw, :$b) { $a = 50; $b }
}
sub p(:$a, :$b) { "$a $b" }
sub pp($p, :$a, :$b) { "$p $a $b" }
sub r(:$a! is rw, :$b) { $a = 50; $b }
my &q = &p;
my $o = C.new;

{ my $c = C.new(v=>2); is q(a => $c.v, b => ($c.v = 7)), '7 7', 'q(a => $c.v, b => ($c.v = 7))' }
{ my $c = C.new(v=>2); is $o.m(a => $c.v, b => ($c.v = 7)), '7 7', '$o.m(a => $c.v, b => ($c.v = 7))' }
{ my $c = C.new(v=>2); is $o.m(:a($c.v = 3), :b($c.v = 7)), '7 7', '$o.m(:a($c.v = 3), :b($c.v = 7))' }
{ my $x = 1; is $o.m(:a($x = 3), :b($x = 7)), '7 7', '$o.m(:a($x = 3), :b($x = 7))' }
{ my $x = 1; is q(:a($x = 3), :b($x = 7)), '7 7', 'q(:a($x = 3), :b($x = 7))' }
{ my @a = 1,2; is $o.m(a => (@a[0] = 3), b => (@a[0] = 7)), '7 7', '$o.m(a => (@a[0] = 3), b => (@a[0] = 7))' }
{ my @a = 1,2; is $o.m(a => @a[0], b => (@a[0] = 7)), '7 7', '$o.m(a => @a[0], b => (@a[0] = 7))' }
{ my @a = 1,2; is p(a => @a[0], b => (@a[0] = 7)), '7 7', 'p(a => @a[0], b => (@a[0] = 7))' }
{ my @a = 1,2; is $o.m(a => @a[0], b => (@a[0] = 7)), '7 7', '$o.m(a => @a[0], b => (@a[0] = 7))' }
{ my $x = 1; is $o.m(a => ++$x, b => ++$x), '2 3', '$o.m(a => ++$x, b => ++$x)' }
{ my $x = 1; is p(a => ++$x, b => ++$x), '2 3', 'p(a => ++$x, b => ++$x)' }
{ my $x = 1; is $o.m(a => ++$x, b => ++$x), '2 3', '$o.m(a => ++$x, b => ++$x)' }
{ my $x = 1; is p(a => ($x += 2), b => ($x += 3)), '6 6', 'p(a => ($x += 2), b => ($x += 3))' }
{ my $x = 1; is $o.m(a => ($x += 2), b => ($x += 3)), '6 6', '$o.m(a => ($x += 2), b => ($x += 3))' }
{ my $x = 1; my $y = 2; is p(a => (1 ?? $x !! $y), b => ($x = 7)), '7 7', 'p(a => (1 ?? $x !! $y), b => ($x = 7))' }
{ my $x = 1; my $y = 2; is $o.m(a => (1 ?? $x !! $y), b => ($x = 7)), '7 7', '$o.m(a => (1 ?? $x !! $y), b => ($x = 7))' }
{ my $x = 1; is p(a => do { $x }, b => ($x = 7)), '7 7', 'p(a => do { $x }, b => ($x = 7))' }
{ my $x = 1; is $o.m(a => do { $x }, b => ($x = 7)), '7 7', '$o.m(a => do { $x }, b => ($x = 7))' }
{ my $x = 1; is p(a => (my $z = 5), b => ($z = 7)), '7 7', 'p(a => (my $z = 5), b => ($z = 7))' }
{ my $x = 1; is $o.m(a => (my $z = 5), b => ($z = 7)), '7 7', '$o.m(a => (my $z = 5), b => ($z = 7))' }
{ my $x = 1; is pp($x, a => ($x = 3), b => ($x = 7)), '7 7 7', 'pp($x, a => ($x = 3), b => ($x = 7))' }
{ my $x = 1; is pp(($x = 2), a => ($x = 3), b => ($x = 7)), '7 7 7', 'pp(($x = 2), a => ($x = 3), b => ($x = 7))' }
{ my $x = 1; is p(a => $x.item, b => ($x = 7)), '7 7', 'p(a => $x.item, b => ($x = 7))' }
{ my $x = 1; is $o.m(a => $x.item, b => ($x = 7)), '7 7', '$o.m(a => $x.item, b => ($x = 7))' }
{ my $x = 1; is p(a => $x + 0, b => ($x = 7)), '1 7', 'p(a => $x + 0, b => ($x = 7))' }
{ my $x = 1; is $o.m(a => $x + 0, b => ($x = 7)), '1 7', '$o.m(a => $x + 0, b => ($x = 7))' }
{ my $c = C.new(v=>[1,2]); is p(a => $c.v[0], b => ($c.v[0] = 7)), '7 7', 'p(a => $c.v[0], b => ($c.v[0] = 7))' }
{ my $c = C.new(v=>[1,2]); is $o.m(a => $c.v[0], b => ($c.v[0] = 7)), '7 7', '$o.m(a => $c.v[0], b => ($c.v[0] = 7))' }
{ my $x = 1; is p(a => ($x //= 3), b => ($x = 7)), '7 7', 'p(a => ($x //= 3), b => ($x = 7))' }
{ my $x = 1; is $o.m(a => ($x //= 3), b => ($x = 7)), '7 7', '$o.m(a => ($x //= 3), b => ($x = 7))' }
{ my $x = 1; is p(a => ($x || 3), b => ($x = 7)), '7 7', 'p(a => ($x || 3), b => ($x = 7))' }
{ my $x = 1; is $o.m(a => ($x || 3), b => ($x = 7)), '7 7', '$o.m(a => ($x || 3), b => ($x = 7))' }
{ my $x = 1; sub g { $x = 8 }; is p(a => ($x = 3), b => g()), '8 8', 'p(a => ($x = 3), b => g())' }
{ my $x = 1; sub g { $x = 8 }; is $o.m(a => ($x = 3), b => g()), '8 8', '$o.m(a => ($x = 3), b => g())' }
{ my $x = 1; my sub g(:$a, :$b) { "$a $b" }; is g(a => ($x = 3), b => ($x = 7)), '7 7', 'g(a => ($x = 3), b => ($x = 7))' }
{ my $x = 1; my multi g(:$a!, :$b!) { "$a $b" }; my multi g(:$c!) { "c$c" }; is g(a => ($x = 3), b => ($x = 7)), '7 7', 'g(a => ($x = 3), b => ($x = 7))' }
{ my @a=1,2; is p(a => (@a[0,1] = 3,4), b => (@a[0,1] = 5,6)), '5 6 5 6', 'p(a => (@a[0,1] = 3,4), b => (@a[0,1] = 5,6))' }
{ my @a=1,2; is $o.m(a => (@a[0,1] = 3,4), b => (@a[0,1] = 5,6)), '5 6 5 6', '$o.m(a => (@a[0,1] = 3,4), b => (@a[0,1] = 5,6))' }
{ my $x = 1; is $o."m"(a => ($x = 3), b => ($x = 7)), '7 7', '$o.m-by-string(a => ($x = 3), b => ($x = 7))' }
{ my $x = 1; is (pp :a($x = 3), :b($x = 7), $x), '7 7 7', 'pp :a($x = 3), :b($x = 7), $x' }
{ my $x = 1; my $y := $x; is p(a => ($y = 3), b => ($x = 7)), '7 7', 'p(a => ($y = 3), b => ($x = 7))' }
{ my $x = 1; my $y := $x; is $o.m(a => ($y = 3), b => ($x = 7)), '7 7', '$o.m(a => ($y = 3), b => ($x = 7))' }
{ my $x = 1; is p(a => ($x), b => ($x = 7)), '7 7', 'p(a => ($x), b => ($x = 7))' }
{ my $x = 1; is $o.m(a => ($x), b => ($x = 7)), '7 7', '$o.m(a => ($x), b => ($x = 7))' }

{
    my $x = 1;
    is r(a => ($x = 3), b => ($x = 7)), 7, 'is rw: the other argument is a value';
    is $x, 50, '... and in the variable';
    is $o.r(a => ($x = 3), b => ($x = 7)), 7, '... of a method';
}
{
    my $c = C.new(v => 2);
    is r(a => ($c.v = 3), b => 1), 1, 'is rw takes the attribute an assignment answers';
    is $c.v, 50, '... and writes it';
    $c.v = 1;
    r(a => ($c.v // 3));
    is $c.v, 50, '... or the one an operator chooses';
    my @a = 1, 2;
    r(a => (@a[0] = 3));
    is @a, [50, 2], '... or the element of an array';
    my %h;
    r(a => (%h<k> = 3));
    is %h<k>, 50, '... or of a hash';
}
{
    my $x = 1;
    r(a => ($x));
    is $x, 50, 'a variable in parentheses is the variable';
    my $pair = (a => ($x));
    $x = 6;
    is $pair.value, 6, '... in a Pair';
}
done-testing;
