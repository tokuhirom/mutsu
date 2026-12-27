use Test;

# A native return type unboxes an object with a box target, and a call of a
# multi whose candidates return natives widens when it is stored.

plan 15;

class BoxedInt { has int $.v is box_target }
class BoxedStr { has str $.v is box_target }
class BoxedNum { has num $.v is box_target }
class Plain { has int $.v }

sub an-int(--> int) { BoxedInt.new(v => 5) }
is an-int(), 5, 'an object with an int box target';
sub returned(--> int) { return BoxedInt.new(v => 6) }
is returned(), 6, 'an explicit return';
sub a-str(--> str) { BoxedStr.new(v => 'b') }
is a-str(), 'b', 'a str box target';
sub a-num(--> num) { BoxedNum.new(v => 2.5e0) }
is a-num(), 2.5e0, 'a num box target';
sub plain(--> int) { Plain.new(v => 5) }
throws-like { plain }, X::TypeCheck::Return, 'an object without one is refused';
sub poly(Mu \x --> int) { x }
is-deeply (poly(BoxedInt.new(v => 1)), poly(Nil), poly(3)), (1, Nil, 3), 'one call site, several kinds';

multi product(int $a, int $b --> int) { $a * $b }
multi product(num $a, num $b --> int) { 1 }
my int $three = 3;
my int $four = 4;
my num $wide;
$wide = product($three, $four);
is $wide, 12e0, 'the int of a multi widens to num';

my int $five = 5;
$wide = -$five * $five;
is $wide, -25e0, 'and so does arithmetic on a negated native';

class Asks {
    multi method ACCEPTS(Junction $topic) { $topic.raku.contains('any') }
    multi method ACCEPTS($topic) { False }
}
ok (1 | 2) ~~ Asks.new, 'a Junction candidate of ACCEPTS takes the topic whole';
nok 1 ~~ Asks.new, 'the other candidate takes anything else';

my $bounds = (1 .. *).int-bounds;
isa-ok $bounds, Failure, 'int-bounds of an endless range is a Failure';
nok $bounds.defined, 'which can be handled';
throws-like { (1 .. *).int-bounds.elems }, X::AdHoc, message => /'integer bounds'/, 'and throws when used';
is-deeply (1 ..^ 5).int-bounds, (1, 4), 'the bounds of a finite range';
is (0 .. <1/0>).sum, Inf, 'a range up to a Rat without a denominator has no end';
