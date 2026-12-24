use Test;

# A return type, and a name after `does` or `hides`, that nothing declares is
# refused when the program is compiled (#23520).

plan 4;

subtest 'a type after returns or of' => {
    for 'sub foo() returns Été { }', 'sub foo() of Été { }' -> $code {
        throws-like $code, X::InvalidType, $code, :typename<Été>,
            message => "Invalid typename 'Été'";
    }
    throws-like 'class A { method m() returns Ete { } }', X::InvalidType, 'of a method',
        :typename<Ete>;
}

subtest 'a type after an arrow' => {
    for 'sub foo(--> Ete) { }', 'my $f = sub (--> Ete) { }', 'my $f = -> --> Ete { }',
        'method foo(--> Ete) { }', 'proto foo(--> Ete) {*}', 'multi foo(--> Ete) { }' -> $code {
        throws-like $code, X::Undeclared, $code, :symbol<Ete>, :what<Type>;
    }
    throws-like 'sub foo(--> Ete:D) { }', X::Undeclared, 'with a smiley', :symbol<Ete:D>;
    lives-ok { EVAL 'my $f = sub (--> Int:D) { 1 }; $f()' }, 'a type that is there';
    lives-ok { EVAL 'my $f = -> --> 5 { }; $f()' }, 'a literal';
    lives-ok { EVAL 'my $f = -> --> True { }; $f()' }, 'a constant';
    lives-ok { EVAL 'my $f = -> ::T $x --> T { $x }; $f(1)' }, 'a type capture';
}

subtest 'a role that is not there' => {
    for 'class A1 does Nope { }', 'class A2 hides Nope { }' -> $code {
        throws-like $code, X::InvalidType, $code, :typename<Nope>;
    }
    my $proc = run $*EXECUTABLE, '-e', 'print 1; class A does Nope { }', :out, :err;
    is $proc.out.slurp(:close), '', 'the program does not start';
    $proc.err.slurp(:close);
    lives-ok { EVAL 'role R1 { }; class A3 does R1 { }' }, 'a role that is there';
    lives-ok { EVAL 'class A4 { role R2 { }; also does R2 }' }, 'one the body declares';
}

subtest 'a type of the setting is always there' => {
    for <Awaitable Iterator CX WrapDispatcher> -> $type {
        lives-ok { EVAL "my \$f = sub (--> $type) \{ }; my \$g = -> --> $type \{ }; sub f() returns $type \{ }" },
            $type;
    }
    # In a tree, which names it without the program's source doing so.
    use experimental :rakuast;
    for <Tappable Metamodel::Naming Awaitable::Handle> -> $type {
        lives-ok { EVAL "if 0 \{ class :: does $type \{ } }".AST }, "$type in a tree";
    }
    lives-ok {
        EVAL 'class A5 does Awaitable { method get-await-handle { }; method subscribe-awaiter(&) { } }'
    }, 'does Awaitable';
}
