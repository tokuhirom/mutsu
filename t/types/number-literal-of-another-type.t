use Test;

# A number literal of another type than its variable's is refused when the
# program is compiled (#23520).

plan 6;

my &refused = -> $code, $value, $vartype, $varname = '$x' {
    throws-like $code, X::Syntax::Number::LiteralType, $code, :$value, :$varname,
        vartype => { .^name eq $vartype };
}

subtest 'in a declaration' => {
    refused 'my Int $x = 4.5', 4.5, 'Int';
    refused 'my Int $x = 4e0', 4e0, 'Int';
    refused 'my Num $x = 4', 4, 'Num';
    refused 'my Rat $x = 4', 4, 'Rat';
    refused 'my Complex $x = 1', 1, 'Complex';
    refused 'my Bool $x = 1', 1, 'Bool';
    refused 'my int $x = 4.5', 4.5, 'Int';
    refused 'my num $x = 4', 4, 'Num';
    refused 'my Int $x = <42+0i>', <42+0i>, 'Int';
    refused 'my num $x; $x = <42+0i>', <42+0i>, 'Num';
    refused 'state Int $x = 4.5', 4.5, 'Int';
    refused 'our Int $x = 4.5', 4.5, 'Int';
    refused 'my Int $x := 4.5', 4.5, 'Int';
    refused 'my $x of Int = 4.5', 4.5, 'Int';
    refused 'my Int @a = 4.5', 4.5, 'Int', '@a';
    refused 'my Int $*x = 4.5', 4.5, 'Int', '$*x';
    refused 'if 0 { my Int $x = 4.5 }', 4.5, 'Int';
}

subtest 'in an assignment' => {
    refused 'my Int $x; $x = 4.5', 4.5, 'Int';
    refused 'my Int $x; sub f { $x = 4.5 }', 4.5, 'Int';
    refused 'my Int $x; my $y = ($x = 4.5)', 4.5, 'Int';
    refused 'my Int:D $x = 1; $x = 4.5', 4.5, 'Int:D';
    lives-ok { EVAL 'my Int $x; { my $x; $x = 4.5 }' }, 'another variable of the name';
    lives-ok { EVAL 'my Int $x; sub f($x is copy) { $x = 4.5 }; f(1)' }, 'a parameter of the name';
    lives-ok { EVAL 'my Int $x; class A { has $.x = 4.5 }' }, 'an attribute of the name';
}

subtest 'as the default of an attribute' => {
    refused 'class B1 { has Int $.x = 4.5 }', 4.5, 'Int', '$.x';
    refused 'class B2 { has Num $!x = 1 }', 1, 'Num', '$!x';
    refused 'class B3 { has num $.x = 1 }', 1, 'Num', '$.x';
}

subtest 'what is judged when the program runs' => {
    for 'my Int $x = -4.5', 'my Int $x = (4.5)', 'my Int $x = 1/2', 'my UInt $x = 4.5',
        'my Int:D $x = 4.5', 'my Int $x = "a"', 'my Int @a; @a[0] = 4.5' -> $code {
        try EVAL $code;
        ok $! ~~ X::TypeCheck && $! !~~ X::Syntax::Number::LiteralType, $code;
    }
    lives-ok { EVAL 'my Int() $x = 4.5; my Real $y = 4.5; my Cool $z = 4e0' }, 'types that take it';
    lives-ok { EVAL 'my Int $x = 4; my Rat $y = 4.5; my Num $z = 4e0; my num $n = pi' },
        'numbers of the type';
}

subtest 'a type of the program under that name' => {
    lives-ok { EVAL 'subset num of Int; my num $r = 500; $r = 501' }, 'a subset';
    lives-ok { EVAL 'constant Int = Rat; my Int $x = 4.5' }, 'a constant';
    lives-ok { EVAL 'sub f(::Int) { my Int $x = 4.5 }; f(4.5)' }, 'a type capture';
    lives-ok { EVAL 'role RN[::Num] { method m { my Num $x = 4 } }; RN[Int].new.m' }, 'a role parameter';
}

subtest 'the message' => {
    sub message($code) {
        (try EVAL $code) // $!.message.subst("\n", ' ', :g)
    }
    is message('my Int $x = 4.5'), 'Cannot assign a literal of type Rat (4.5) to a variable ($x) '
        ~ 'of type Int. You can declare the variable to be of type Real, or try to coerce the '
        ~ 'value with 4.5.Int or Int(4.5), or just write the value as 4.', 'Int';
    is message('my num $x = 4'), 'Cannot assign a literal of type Int (4) to a native variable '
        ~ '($x) of type num. You can declare the variable to be of type Real, or try to coerce the '
        ~ 'value with 4.Num or Num(4).', 'num';
    like message('my Bool $x = 1'), /'of type Int, or' .* 'as Bool::True.'/, 'Bool';
    like message('my Complex $x = 1'), /'of type Numeric, or' .* 'as <1+0i>.'/, 'Complex';
    like message('my Rat $x = <42+0i>'), /'(<42+0i>)' .* 'of type Numeric, or' .* 'as 42.0.'/, 'Rat';
    unlike message('my Rat $x = <42+3i>'), /'just write'/, 'a complex number with no other spelling';
    like message('my FatRat $x = 4.5'), /'of type Rational, or' .* 'as FatRat.new(9, 2).'/, 'FatRat';
}
