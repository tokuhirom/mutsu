use Test;

# Scalar parameters typed `Callable` or `Code`, called repeatedly from one
# place with different arguments.

my \ROUNDS = 3;
plan 20 * ROUNDS + 2;

sub callable(Callable $f)       { $f(20) }
sub code(Code $f)               { $f(20) }
sub defined-code(Code:D $f)     { $f(20) }
sub callable-d(Callable:D $f)   { $f(20) }
sub optional(Callable $f?)      { $f.defined ?? $f(20) !! 'none' }
sub defaulted(Callable $f = { "default $_" }) { $f(20) }
sub name(Callable $f)           { $f.^name }
sub named(Callable :$f)         { $f(20) }
sub assigns(Callable $f)        { $f = 1 }
sub copies(Callable $f is copy) { $f = { "copied $_" }; $f(20) }
sub block-only(Block $b)        { $b(20) }
sub routine-only(Routine $r)    { $r(20) }
class Applies { method run(Callable $f) { $f(20) }; method named(Code :$f) { $f(20) } }
class Functor does Callable { method CALL-ME($x) { "functor $x" } }

sub twice($x) { $x * 2 }
my $offset = 3;
my $one = 1;

for ^ROUNDS {
    my $block = { $_ + $offset };
    my &pointy = -> $x { "pointy $x" };
    is callable(&twice), 40, 'a sub';
    is callable($block), 23, 'a block that reads an outer variable';
    is callable(&pointy), 'pointy 20', 'a pointy block';
    is callable(* + 1), 21, 'a WhateverCode';
    is callable({ $^a - 1 }), 19, 'a block with a placeholder';
    is callable(Functor.new), 'functor 20', 'an object that does Callable';
    is code(&twice), 40, 'Code: a sub';
    is code(* - 1), 19, 'Code: a WhateverCode';
    is defined-code($block), 23, 'Code:D';
    is callable-d(&twice), 40, 'Callable:D';
    is optional() ~ optional(&twice), 'none40', 'optional, omitted and given';
    is defaulted() ~ defaulted(&twice), 'default 2040', 'defaulted, omitted and given';
    is name(&twice) ~ name($block), 'SubBlock', 'the argument keeps its type';
    is named(f => &twice), 40, 'a named parameter';
    is Applies.new.run(&twice) ~ Applies.new.named(:f($block)), '4023', 'method parameters';
    is copies(&twice), 'copied 20', '`is copy`';
    throws-like { callable($one) }, X::TypeCheck::Binding::Parameter, 'an Int is refused';
    throws-like { code(Functor.new) }, X::TypeCheck::Binding::Parameter,
        'an object that does Callable is no Code';
    throws-like { assigns(&twice) }, Exception, 'the parameter is read-only';
    throws-like { defined-code(Code) }, X::Parameter::InvalidConcreteness, 'a type object for :D';
}

is block-only({ $_ }), 20, 'Block';
dies-ok { routine-only({ $_ }) }, 'Routine refuses a block';
