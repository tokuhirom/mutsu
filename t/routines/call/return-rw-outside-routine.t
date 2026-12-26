use v6;
use Test;

# `return-rw` that no routine encloses is refused, as `return` is.

plan 13;

sub refusal(&code) {
    try code();
    $! ~~ X::ControlFlow::Return ?? $!.message !! $!.raku
}

my constant OUTSIDE = 'Attempt to return outside of any Routine';

is refusal({ return-rw 1 }), OUTSIDE, 'in a block';
is refusal({ return-rw }), OUTSIDE, 'without a value';
is refusal({ return-rw 1, 2 }), OUTSIDE, 'with two';
my &pointy = -> $c { return-rw $c };
is refusal({ pointy(1) }), OUTSIDE, 'in a pointy block';
is refusal({ (1, 2).map({ return-rw $_ }).eager }), OUTSIDE, 'in a .map block';
is refusal({ EVAL 'return-rw 7' }), OUTSIDE, 'in an EVAL';

my $ran = 0;
sub calls(&code) { code(); 9 }
is refusal({ calls({ return-rw $ran++ }) }), OUTSIDE,
    'the routine that calls the block does not enclose it';
is $ran, 1, 'the operand runs first';

sub maker { my &inner = { return-rw 3 }; &inner }
my &left = maker();
like refusal({ left() }), /'outside of immediately-enclosing Routine'/,
    'a block whose routine has returned';

sub through-map { (1, 2).map({ return-rw $_ if $_ == 2 }).eager; 0 }
is through-map(), 2, 'a .map block returns from the routine around it';
sub by-eval { EVAL 'return-rw 7'; 8 }
is by-eval(), 7, 'so does an EVAL';
my $target = 1;
sub container is rw { { return-rw $target } }
container() = 5;
is $target, 5, 'and the container goes with it';

sub as-term { 0 or return 5, 6; 0 }
is-deeply as-term(), (5, 6), 'return in an expression returns from the routine';
