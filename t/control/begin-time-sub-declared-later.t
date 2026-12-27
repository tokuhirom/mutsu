use Test;

# Rakudo runs a BEGIN body, a constant's or enum's value and a trait's argument
# while it compiles, when a routine declared further down does not exist yet
# (#9927).

plan 45;

sub undeclared(Str $code, Str $what) {
    throws-like $code, X::Undeclared::Symbols, $what;
}

undeclared 'BEGIN f(); sub f { 42 }', 'BEGIN statement';
undeclared 'my $x = BEGIN f(); sub f { 42 }', 'BEGIN expression';
undeclared 'BEGIN { 0 ?? f() !! 2 }; sub f { 4 }', 'a branch that does not run';
undeclared 'BEGIN { f() if 0 }; sub f { 4 }', 'a statement modifier is no block';
undeclared 'constant X = f(); sub f { 42 }', 'constant';
undeclared 'constant X = f; sub f { 42 }', 'constant, a call without parentheses';
undeclared 'constant X = 0 ?? f() !! 2; sub f { 4 }', 'constant, a branch that does not run';
undeclared 'constant X = try f(); sub f { 4 }', 'constant, a prefix try';
undeclared 'class A { constant Y = q(); sub q { 1 } }', 'constant in a class';
undeclared 'class A { constant Y = q() }; sub q { 1 }', 'constant in a class, sub after it';
undeclared 'sub x { constant Y = k(); sub k { 3 }; Y }', 'constant in a routine';
undeclared 'sub x { BEGIN k(); sub k { 3 } }', 'BEGIN in a routine';
undeclared 'class A { method m { BEGIN k() } }; sub k { 3 }', 'BEGIN in a method';
undeclared 'enum E (a => f()); sub f { 4 }', 'enum value';
undeclared 'class C { enum E (a => f()); sub f { 4 } }', 'enum value in a class';
undeclared 'my $x is default(k()); sub k { 3 }', 'variable trait argument';
undeclared 'class B { has $.x is default(k()); sub k { 3 } }', 'attribute trait argument';
undeclared 'role R[$x] { }; class C does R[f()] { }; sub f { 3 }', 'role argument';

throws-like 'constant K = &f; sub f { 4 }', X::Comp::BeginTime, 'a code object read by a constant',
    message => /'Could not find a compile-time-value for lexical &f'/;
throws-like 'BEGIN &f.defined; sub f { 4 }', Exception, 'a code object read by a BEGIN',
    message => 'Could not find a compile-time-value for lexical &f';

# Reached through other code, the error is what the BEGIN died of.
throws-like 'sub g { f() }; BEGIN g(); sub f { 42 }', X::Comp::BeginTime, 'through a routine',
    exception => X::Undeclared::Symbols, use-case => 'evaluating a BEGIN';
throws-like 'sub g { &f.defined }; BEGIN g(); sub f { 42 }', X::Comp::BeginTime,
    'a code object read through a routine', exception => X::Comp::AdHoc;

# A trait handler runs when its declaration is compiled.
my constant TRAIT = 'multi sub trait_mod:<is>(%s $r, :$foo!) { h() }; ';
for Routine   => 'sub a is foo { }',
    Variable  => 'my $a is foo',
    Attribute => 'class T { has $.a is foo }',
    'Mu:U'    => 'class U is foo { }',
    Parameter => 'sub t($x is foo) { }',
    Method    => 'class M { method z is foo { } }' {
    my $handler = TRAIT.sprintf(.key ~~ Str ?? .key !! .key.^name);
    undeclared $handler ~ .value ~ '; sub h { 1 }', "a handler of {.value}";
    lives-ok { EVAL $handler ~ 'sub h { 1 }; ' ~ .value.trans('TUM' => 'VWX') ~ '; 1' },
        "a handler of {.value}, its sub declared first";
}

# What a BEGIN dies of.
throws-like 'BEGIN die "x"', X::Comp::BeginTime, 'BEGIN',
    message => "An exception X::AdHoc+\{X::Comp} occurred while evaluating a BEGIN:\nx",
    use-case => 'evaluating a BEGIN', exception => X::Comp;
throws-like 'constant Q = die "x"', X::Comp::BeginTime, 'constant',
    message => "An exception X::AdHoc+\{X::Comp} occurred while evaluating a BEGIN:\nx";
throws-like 'CHECK die "x"', X::Comp::BeginTime, 'CHECK',
    message => "An exception X::AdHoc occurred while evaluating a CHECK:\nx",
    use-case => 'evaluating a CHECK', exception => X::AdHoc;

# What stays allowed.
is EVAL('sub k { 2 }; { constant Y = k(); sub k { 1 }; Y }'), 2,
    'the enclosing scope\'s routine answers before an inner one is declared';
is EVAL('constant X = { f() }; sub f { 4 }; X.()'), 4, 'a closure resolves when it runs';
is EVAL('constant X = sub { f() }; sub f { 4 }; X.()'), 4, 'so does an anonymous sub';
is EVAL('BEGIN try f(); sub f { 42 }; 7'), 7, 'a try catches it in a BEGIN';
is EVAL('multi k(Int) { 1 }; constant Y = k(3); multi k(Str) { 2 }; Y'), 1,
    'a multi sees the candidates declared so far';
is EVAL('BEGIN { my $r = h(); sub h { 5 }; $r }; 6'), 6, 'a routine of the BEGIN\'s own block';
is EVAL('constant Y = abs(-3); sub abs($x) { 7 }; Y'), 3, 'a core routine answers';
is EVAL('sub x { f() }; sub f { 4 }; x'), 4, 'ordinary code sees the whole scope';
