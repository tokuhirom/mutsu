use Test;

# The enums `GLOBAL::` lists. Each program needs a root of its own.
plan 5;

sub shows(Str $code, Str $expected) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    is $proc.out.slurp(:close).trim, $expected, $code;
}

shows 'enum E <x y>; sub f { GLOBAL::.keys.sort }; say f', '(E x y)';
shows 'enum <x y>; sub f { GLOBAL::.keys.sort }; say f', '(x y)';
shows 'enum Order2 <x>; sub f { OUR::.keys.sort, GLOBAL::<Order2>.raku, GLOBAL::<x>:exists }; say f', '((Order2 x) Order2 True)';
shows 'package P { enum E <x y> }; say GLOBAL::.keys', '(P)';
shows 'package P { package Q { enum E <x y> } }; say GLOBAL::.keys.sort, P::.keys.sort', '(P)(Q)';
