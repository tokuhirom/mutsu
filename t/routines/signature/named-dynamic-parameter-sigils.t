use v6;
use Test;

# A named parameter that is a dynamic array, hash or code variable (#24283).
plan 13;

sub items { @*A.elems }
sub sizes { %*H.elems }
sub call { &*C(3) }

sub take-array(:@*A) { items }
is take-array(A => [1, 2]), 2, ':@*A';
is take-array(:A[1, 2, 3]), 3, ':@*A from a colon pair';
sub take-hash(:%*H) { sizes }
is take-hash(H => {a => 1}), 1, ':%*H';
sub take-code(:&*C) { call }
is take-code(C => * + 1), 4, ':&*C';
my $block = -> :@*A { items };
is $block(A => [1, 2]), 2, 'in the signature of a block';
sub take-default(:@*A = [1, 2, 3]) { items }
is take-default(), 3, 'a default';
is take-default(A => [1]), 1, 'an argument instead of the default';
class C { method m(:@*A) { items } }
is C.m(:A[1, 2]), 2, 'in a method';
multi several(:@*A!) { items }
multi several() { 'none' }
is several(A => (1, 2)), 2, 'a multi candidate that requires it';
is several(), 'none', 'the candidate without it';
sub take-typed(Int :@*A) { items }
is take-typed(A => Array[Int].new(1, 2)), 2, 'a typed one';
throws-like { take-typed(A => ['a']) }, X::TypeCheck::Binding::Parameter, 'the type is checked';
throws-like { take-array(B => 1) }, Exception, message => /'Unexpected named argument'/, 'another name is refused';
