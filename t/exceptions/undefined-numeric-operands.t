use Test;

# Undefined operands of the numeric operators and methods (#23106).

my @warned;
sub warned(&code) {
    @warned = ();
    my $result;
    {
        $result = code();
        CONTROL { when CX::Warn { @warned.push: .message.lines[0]; .resume } }
    }
    $result
}
sub uninit($type) { "Use of uninitialized value of type $type in numeric context" }

plan 20;

subtest 'integer infixes warn and count a type object as 0', {
    plan 24;
    for &[gcd], 2, &[lcm], 0, &[+&], 0, &[+|], 2, &[+^], 2, &[+<], 0, &[+>], 0, &[%%], True -> &op, $want {
        for Any, Int, Str -> $type {
            my $got = warned { op($type, 2) };
            ok $got === $want && @warned eqv [uninit($type.^name)], "&op.name() with $type.^name()";
        }
    }
}

subtest 'the operator forms agree with the routines', {
    plan 6;
    is-deeply warned({ Int gcd 2 }), 2, 'gcd';
    is-deeply warned({ Int %% 2 }), True, '%% after a type name is the infix';
    is-deeply warned({ [+&] Any, 2 }), 0, '[+&]';
    is-deeply warned({ [gcd] Any, 2 }), 2, '[gcd]';
    is-deeply warned({ +^Any }), -1, 'prefix +^';
    is-deeply @warned, [uninit('Any')], '... with its warning';
}

subtest 'the variable is named where rakudo names it', {
    plan 3;
    my $x;
    warned { $x gcd 2 };
    is @warned[0], 'Use of uninitialized value $x of type Any in numeric context', 'gcd';
    warned { $x %% 2 };
    is @warned[0], 'Use of uninitialized value $x of type Any in numeric context', '%%';
    warned { $x <=> 0 };
    is @warned[0], 'Use of uninitialized value $x of type Any in numeric context', '<=>';
}

subtest 'mod asks twice, div asks for Int', {
    plan 6;
    is-deeply warned({ Num mod 2 }), 0e0, 'Num mod 2';
    is +@warned, 2, '... warns twice';
    is-deeply warned({ Any div 2 }), 0, 'Any div 2';
    throws-like { Num div 2 }, X::Parameter::InvalidConcreteness, 'Num div 2';
    throws-like { Rat div 2 }, X::Parameter::InvalidConcreteness, :message(/"'Rational'"/), 'Rat div 2';
    dies-ok { Int div 2 }, 'Int div 2';
}

subtest 'Mu has no candidate', {
    plan 6;
    throws-like { Mu gcd 2 }, X::Multi::NoMatch, 'gcd';
    throws-like { Mu +& 2 }, X::Multi::NoMatch, '+&';
    throws-like { Mu == 0 }, X::Multi::NoMatch, '==';
    throws-like { Mu < 0 }, X::Multi::NoMatch, '<';
    throws-like { Mu <=> 0 }, X::Multi::NoMatch, '<=>';
    throws-like { [+] Mu, 1 }, X::Multi::NoMatch, '[+]';
}

subtest 'Nil', {
    plan 4;
    is-deeply warned({ -Nil }), 0, 'prefix -';
    is-deeply @warned, ['Use of Nil in numeric context'], '... warns';
    is-deeply warned({ Nil <=> 0 }), Same, '<=>';
    is-deeply warned({ Nil +| 4 }), 4, '+|';
}

subtest 'compound assignment starts from the operator\'s own value', {
    plan 11;
    is-deeply warned({ my $x; $x +|= 4; $x }), 4, '+|=';
    is-deeply @warned, [], '... without a warning';
    is-deeply warned({ my $x; $x +^= 4; $x }), 4, '+^=';
    is-deeply warned({ my $x; $x +&= 4; $x }), 4, '+&= starts with all bits set';
    is-deeply warned({ my %h; %h<a> +|= 4; %h<a> }), 4, 'a hash element';
    is-deeply @warned, [], '... without a warning';
    throws-like { my $x; $x +<= 4 }, X::NoZeroArgMeaning, '+<=';
    throws-like { my $x; $x +>= 4 }, X::NoZeroArgMeaning, '+>=';
    throws-like { my $x; $x %%= 4 }, X::NoZeroArgMeaning, '%%=';
    throws-like { my $x; $x x= 4 }, X::NoZeroArgMeaning, 'x=';
    dies-ok { my %h; %h<a> mod= 4 }, 'mod= on an element';
}

subtest 'arithmetic', {
    plan 7;
    is-deeply warned({ [+] Any, 1 }), 1, '[+] Any, 1';
    is-deeply @warned, [uninit('Any')], '... warns';
    is-deeply warned({ [+] Int }), 0, '[+] Int';
    is-deeply warned({ (Any, 1).sum }), 1, '.sum';
    is-deeply warned({ (1..3, Any).sum }), 3, '.sum counts a range';
    throws-like { [+] Int, 1 }, X::Numeric::Uninitialized, '[+] Int, 1';
    throws-like { IntStr + 1 }, X::Numeric::Uninitialized, 'IntStr + 1';
}

subtest 'reductions of one value', {
    plan 6;
    is-deeply ([max] Int), -Inf, '[max]';
    is-deeply ([min] Str), Inf, '[min]';
    is-deeply ([minmax] 3), 3..3, '[minmax]';
    is-deeply ([%%] 3), True, '[%%]';
    dies-ok { [div] 3 }, '[div] needs two';
    isa-ok ([+] "a"), Failure, '[+] "a" is a Failure';
}

subtest 'min, max and minmax skip an undefined value', {
    plan 8;
    is-deeply (Int max 1), 1, 'max after a type name is the infix';
    is-deeply max(Any, Any), -Inf, 'max(Any, Any)';
    is-deeply min(Any, Any), Inf, 'min(Any, Any)';
    is-deeply (Any, 3, 1).minmax, 1..3, '.minmax';
    is-deeply (Any, Any).minmax, Inf..-Inf, '.minmax of nothing defined';
    is-deeply (Any minmax 1), 1..1, 'infix minmax';
    throws-like { Int.max }, X::Multi::NoMatch, 'Int.max';
    throws-like { Nil.max }, X::Multi::NoMatch, 'Nil.max';
}

subtest 'numeric methods of a type object', {
    plan 8;
    throws-like { Int.sin }, X::Numeric::Uninitialized, 'Int.sin';
    throws-like { Num.sqrt }, X::Multi::NoMatch, 'Num.sqrt';
    throws-like { Int.abs }, X::Parameter::InvalidConcreteness, 'Int.abs';
    is-deeply warned({ Str.sin }), 0e0, 'Str.sin';
    is-deeply @warned, [uninit('Str')], '... warns';
    is-deeply warned({ Complex.sign }), 0, 'Complex.sign answers for its zero';
    is-deeply warned({ abs(Int) }), 0, 'abs(Int)';
    is-deeply warned({ log(Str, 2) }), -Inf, 'log(Str, 2)';
}

subtest 'conversions of a type object', {
    plan 8;
    throws-like { Int.UInt }, X::Numeric::Uninitialized, 'Int.UInt';
    throws-like { Int.Bridge }, X::Numeric::Uninitialized, 'Int.Bridge';
    throws-like { Num.UInt }, X::Parameter::InvalidConcreteness, 'Num.UInt';
    throws-like { Rat.Int }, X::Parameter::InvalidConcreteness, :message(/"'Rational'"/), 'Rat.Int';
    throws-like { Bool.Num }, X::Parameter::InvalidConcreteness, 'Bool.Num';
    is-deeply warned({ Str.Rat }), 0.0, 'Str.Rat';
    is-deeply warned({ Cool.Complex }), 0+0i, 'Cool.Complex';
    is-deeply warned({ Real.Numeric }), 0, 'Real.Numeric';
}

is-deeply warned({ atan2(Numeric, 1) }), 0e0, 'atan2(Numeric, 1)';

throws-like { chr(Int) }, X::Multi::NoMatch, :message(/'chr(Int:U: )'/), 'chr(Int)';

# Complex arithmetic on defined values.
is (-<1+0i>).raku, '<-1-0i>', 'prefix - negates both parts';
is (1 - <0+0i>).raku, '<1-0i>', 'Real - Complex negates the imaginary part';
is (1 / <0+0i>).raku, '<NaN+NaN\i>', 'a zero Complex divisor is no exception';
is-deeply <3+0i> % 2, 1e0, 'Complex % Int works on the real part';
throws-like { <3+1i> div 2 }, X::Numeric::Real, 'a non-real Complex has no div';
is-deeply 0.log(2), -Inf, '0.log(2)';
