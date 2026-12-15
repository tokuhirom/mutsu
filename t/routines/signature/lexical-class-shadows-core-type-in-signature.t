use Test;

# A parameter or return type spelled like a core type that a lexical class
# shadows (`my class Int { }`) names the lexical class, as a `my Int $x`
# declaration's does (#22349).

plan 9;

{
    my class Int { }
    sub g(Int $p) { 'g' }
    sub h(--> Int) { 5 }
    sub h-ok(--> Int) { Int.new }
    sub h2() returns Int { 5 }
    my $pointy = -> Int $x { 'p' };
    my $anon = sub (Int $x) { 's' };

    my $e = try { g(|(5,)); Nil } // $!;
    isa-ok $e, X::TypeCheck::Binding::Parameter, 'a core Int fails a lexical-Int parameter';
    is g(Int.new), 'g', 'an instance of the lexical class binds';
    isa-ok (try { h(); Nil } // $!), X::TypeCheck::Return, '--> lexical Int rejects a core Int';
    isa-ok h-ok(), Int, '--> lexical Int returns the lexical class';
    isa-ok (try { h2(); Nil } // $!), X::TypeCheck::Return, 'returns lexical Int rejects a core Int';
    isa-ok (try { $pointy(5); Nil } // $!), X::TypeCheck::Binding::Parameter, 'pointy block parameter';
    isa-ok (try { $anon(5); Nil } // $!), X::TypeCheck::Binding::Parameter, 'anonymous sub parameter';
    is $pointy(Int.new), 'p', 'pointy block binds the lexical class';
}

sub k(Int $x) { $x + 1 }
is k(3), 4, 'outside the block, Int is the core type';
