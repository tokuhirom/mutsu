use Test;

# What a lookup resolves to for the names of an enum, a subset, an import, the
# calling scope and the variables a scope declares by itself, measured on
# rakudo 2026.12 (#24929).

plan 68;

class Caller-Class { class Inner { } }
subset Caller-Subset of Int;
constant caller-const = 5;
enum Caller-Enum <caller-a>;
sub caller-sub() { 3 }
my $caller-var = 42;
my @caller-array = 1, 2;

sub lookups($code, $type) {
    my @found;
    my &walk = -> $node {
        @found.push: $node if $node.^name eq "RakuAST::$type";
        $node.visit-children(&walk);
    }
    walk($code.AST);
    @found
}
sub shown($code, $type) {
    given lookups($code, $type).tail {
        (.is-resolved, .resolution.^name.subst('RakuAST::'), (try .resolved-value.raku) // $!.^name)
    }
}
sub resolves($code, $type, $class, $value, $label = "$code: $type") {
    is-deeply shown($code, $type), (True, $class, $value), $label;
}

# Enums and subsets
constant Constant = 'VarDeclaration::Implicit::Constant';
constant Member   = 'VarDeclaration::Implicit::EnumValue';
resolves 'enum E1 <a1 b1>; E1', 'Type::Simple', Constant, 'E1';
resolves 'enum E2 <a2 b2>; b2', 'Term::Name', Member, 'E2::b2';
resolves 'my enum E3 (a3 => 5); a3', 'Term::Name', Member, 'E3::a3';
resolves 'enum E4 (a4 => "s"); { a4 }', 'Term::Name', Member, 'E4::a4';
resolves 'enum E5 «:a5(3) b5»; b5', 'Term::Name', Member, 'E5::b5';
resolves 'class C6 { enum E6 <a6>; method m { a6 } }', 'Term::Name', Member, 'E6::a6';
resolves 'enum E7 <a7>; E7::a7', 'Term::Name', 'Declaration::ResolvedConstant', 'E7::a7';
resolves 'enum <a8 b8>; b8', 'Term::Name', Member, '::b8';
resolves 'enum E9 <a9>; sub f(E9 $x) { }', 'Type::Simple', Constant, 'E9';
resolves 'my subset S10 of Int; S10', 'Type::Simple', Constant, 'S10';
is lookups('enum E11 (a11 => 1, b11 => 7); b11', 'Term::Name').tail.resolved-value.value, 7,
    'the value of a member';
given lookups('enum E12 <a12>; a12', 'Term::Name').tail.resolution {
    is .name, 'a12', 'a member declaration has a name';
    is .lexical-name, 'a12', '... a lexical name';
    is .scope, 'our', '... a scope';
    is .value.raku, 'E12::a12', '... a value';
    is .compile-time-value.raku, 'E12::a12', '... that is known at compile time';
    ok .has-compile-time-value, '... and says so';
}
given lookups('enum E13 <a13>; E13', 'Type::Simple').tail.resolution {
    is .name, 'E13', 'an enum declaration has a name';
    is .scope, 'our', '... a scope';
    is .value.raku, 'E13', '... a value';
    ok .has-compile-time-value, '... known at compile time';
}

# Members of packages
constant Resolved = 'Declaration::ResolvedConstant';
resolves 'module M30 { class C30 { } }; M30::C30', 'Type::Simple', Resolved, 'M30::C30';
resolves 'module M31 { class C31 { class D31 { } } }; M31::C31::D31', 'Type::Simple', Resolved,
    'M31::C31::D31';
resolves 'module M32 { class C32 { }; M32::C32 }', 'Type::Simple', Resolved, 'M32::C32';
resolves 'class C33::D33 { }; C33::D33', 'Type::Simple', Resolved, 'C33::D33';
resolves 'module M34 { our constant c34 = 3 }; M34::c34', 'Term::Name', Resolved, '3';
resolves 'module M35 { enum E35 <a35> }; M35::E35::a35', 'Term::Name', Resolved, 'E35::a35';
resolves 'module M36 { enum E36 <a36> }; M36::a36', 'Term::Name', Resolved, 'E36::a36';
is lookups('module M37 { class C37 { }; C37 }', 'Type::Simple').tail.resolution.lexical-name, 'C37',
    'a nested package goes by the name of its scope';
resolves 'module M38 { our $x = 3 }; $M38::x', 'Var::Package', 'Declaration::LexicalPackage', 'M38';

# Compiler constants
resolves 'module M20 { $?MODULE }', 'Var::Compiler::Lookup', Constant, 'M20';
resolves 'module M21 { class C21 { $?MODULE } }', 'Var::Compiler::Lookup', Constant, 'M21';
resolves 'class C22 { module M22 { $?CLASS } }', 'Var::Compiler::Lookup', Constant, 'C22';
given lookups('role R23 { method m { $?CLASS } }', 'Var::Compiler::Lookup').tail {
    is .resolution.^name, 'RakuAST::Type::Capture', '$?CLASS in a role';
    is .resolved-value.^name, '$?CLASS', '... is the class it will be done by';
}
is lookups('role R24 { method m { } }', 'Type::Simple').tail.resolution.^name,
    'RakuAST::Type::Capture', 'the invocant of a role method';
is lookups('role R25 { method m { $?CLASS } }', 'Var::Compiler::Lookup').tail.resolution.lexical-name,
    '$?CLASS', 'the lexical name of $?CLASS in a role';

# Special variables
constant None = 'X::Method::NotFound';
resolves '$_', 'Var::Lexical', 'VarDeclaration::Implicit::BlockTopic', None;
resolves 'sub f { for 1 { $_ } }', 'Var::Lexical', 'VarDeclaration::Implicit::BlockTopic', None;
resolves '{ $/ }', 'Var::Lexical', 'VarDeclaration::Implicit::Outer', 'Nil';
resolves '$!', 'Var::Lexical', 'Declaration::External', None;
resolves 'my method m { { $_ } }', 'Var::Lexical', 'VarDeclaration::Implicit::Special', 'Any';
resolves 'my method m { $/ }', 'Var::Lexical', 'VarDeclaration::Implicit::Special', 'Nil';
resolves 'my method m { $! }', 'Var::Lexical', 'VarDeclaration::Implicit::Special', 'Nil';
resolves 'my method m($_) { $_ }', 'Var::Lexical', 'ParameterTarget::Var', 'Any';
resolves 'sub f($_) { { $_ } }', 'Var::Lexical', 'ParameterTarget::Var', 'Any';
is lookups('$_', 'Var::Lexical').tail.resolution.name, '$_', 'the topic declaration has a name';
nok lookups('$_', 'Var::Lexical').tail.resolution.has-compile-time-value, '... and no value';
is lookups('sub f { &?ROUTINE }', 'Var::Compiler::Routine').tail.resolution.name, '&?ROUTINE',
    '&?ROUTINE too';

# Routines
is-deeply shown('use Test; is-deeply(1, 1)', 'Call::Name'),
    (True, 'Declaration::Import', &is-deeply.raku), 'an imported routine';
is-deeply shown('{ use Test; &is-deeply }', 'Var::Lexical'),
    (True, 'Declaration::Import', &is-deeply.raku), '... of a block';
is lookups('use Test; &ok', 'Var::Lexical').tail.resolution.scope, 'my', 'the scope of an import';
resolves 'multi f1(Int) { }; multi f1(Str) { }; f1(1)', 'Call::Name', 'Sub', 'proto sub f1 (|) {*}';
is lookups('sub f2 { }; f2()', 'Call::Name').tail.resolution.lexical-name, '&f2',
    'the lexical name of a sub';

# The calling scope
constant External = 'Declaration::External';
resolves '$caller-var', 'Var::Lexical', External, None;
resolves '{ @caller-array }', 'Var::Lexical', External, None;
resolves 'caller-sub()', 'Call::Name', External, None;
resolves '&caller-sub', 'Var::Lexical', External, None;
resolves 'Caller-Class', 'Term::Name', External, None;
resolves 'Caller-Subset', 'Term::Name', External, None;
resolves 'caller-const', 'Term::Name', External, None;
resolves 'caller-a', 'Term::Name', External, None;
resolves 'Caller-Enum::caller-a', 'Term::Name', 'Declaration::ResolvedConstant', 
    'Caller-Enum::<caller-a>';
resolves 'my Caller-Class $x', 'Type::Simple', 'Declaration::External::Constant', 'Caller-Class';
is lookups('$caller-var', 'Var::Lexical').tail.resolution.lexical-name, '$caller-var',
    'an outer variable is named';

# The unit of a file declares its own special variables
my $unit = q:to/CODE/;
    use experimental :rakuast;
    BEGIN $*CU.add-check-code: {
        my &walk = -> $node {
            print $node.name, ' ', $node.resolution.^name.split('::').tail, ';'
                if $node.^name eq 'RakuAST::Var::Lexical';
            $node.visit-children(&walk);
        }
        walk($*CU.statement-list.statements[*-1]);
    }
    { $_ = $/; $_ = $! }
    CODE
my $run = run $*EXECUTABLE, '-e', $unit, :out, :err;
is $run.out.slurp(:close), '$_ Special;$/ Special;$_ Special;$! Special;', 'in the unit of a file';
is $run.err.slurp(:close), '', '... without a complaint';
is $run.exitcode, 0, '... and it runs';
