use Test;

# Rakudo mixes `Callable[T]` into any code object declared `--> T`: a
# `Method`, a `Submethod` and a pointy `Block` as well as a `Sub` (#20260).

plan 14;

class C {
    method m(--> Int) { 1 }
    submethod s(--> Str) { '' }
    method n() { 1 }
}

is C.^find_method('m').WHAT.gist, '(Method+{Callable[Int]})', 'a method object';
is C.^find_method('m').^name, 'Method+{Callable[Int]}', 'and its .^name';
is C.^find_method('s').WHAT.gist, '(Submethod+{Callable[Str]})', 'a submethod object';
is C.^find_method('n').WHAT.gist, '(Method)', 'a method without a return type stays plain';

my $m = method (--> Int) { 1 };
is $m.WHAT.gist, '(Method+{Callable[Int]})', 'an anonymous method';
is $m.^name, 'Method+{Callable[Int]}', 'and its .^name';
ok $m.WHAT ~~ Callable[Int], 'its type object smartmatches Callable[Int]';

my $b = -> --> Int { 1 };
is $b.WHAT.gist, '(Block+{Callable[Int]})', 'a pointy block';
ok $b.WHAT === (Block but Callable[Int]), 'it is the type object Block but Callable[Int] makes';
is (-> { 1 }).WHAT.gist, '(Block)', 'a block without a return type stays plain';

sub outer(--> Int) {
    my $inner = { 1 };
    is $inner.WHAT.gist, '(Block)', "a block inside a typed sub does not take the sub's return type";
    1
}
outer();

class D {
    #| documented
    method dm(--> Int) { 1 }
}
my $decl = $=pod.first(* ~~ Pod::Block::Declarator);
is $decl.WHEREFORE.^name, 'Method+{Callable[Int]}', "a declarator's method";
ok $decl.WHEREFORE ~~ Method, 'is still a Method';
is $decl.WHEREFORE.WHY.Str, 'documented', 'and keeps its documentation';
