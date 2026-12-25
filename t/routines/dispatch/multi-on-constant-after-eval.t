use Test;

# A multi declared on the other name that a constant gives an operator, after
# a block of the program ran an EVAL.

plan 6;

sub run(&code) { code() }
run { EVAL '1' }

multi sub infix:<times>(Int $a, Int $b) { $a * $b }
constant &infix:<fold> := &infix:<times>;
multi sub infix:<fold>(Str $a, Int $b) { $a x $b }

is 3 fold 4, 12, 'the other name has the first candidate';
is 'a' fold 3, 'aaa', 'and its own';
is 'a' times 3, 'aaa', 'which the first name has too';

# A `;;` that ends a signature marks no parameter.
is :($a, $b;; ).params.map({ ?.multi-invocant }).List, (True, True), 'a signature that ends with ;;';
is (sub ($a, $b, $c;;) { $a + $b + $c })(1, 2, 3), 6, 'a sub with one';
is :($a;; ).raku, ':($a)', '.raku';
