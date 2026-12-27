use v6;
use Test;

# Declarations and binds Rakudo refuses at compile time.

plan 11;

throws-like 'class C { use lib "x" }', X::Comp, message => /"'use lib' inside a class"/,
    'use lib in a class';
throws-like 'module M { use lib "x" }', X::Comp, message => /"'use lib' inside a module"/,
    'use lib in a module';
throws-like 'react { QUIT -> $e { } }', X::Comp, message => /"Missing block"/,
    'QUIT takes a plain block';
throws-like 'my :(5) = \(5)', X::Syntax::Variable::SignatureAssignment, 'assignment to a signature';
throws-like 'my :(5);', X::Syntax::Variable::SignatureWithoutInitializer, 'a signature without a value';
lives-ok { EVAL 'my :($a) := \(5); $a' }, 'a signature that is bound';
throws-like '.foo := 3', X::Comp, message => /"Cannot use bind operator with this left-hand side"/,
    'a bind to a method call';
throws-like 'class MY::Foo { }', X::Comp, 'a class in a pseudo package';
throws-like 'role MY::Foo { }', X::Comp, 'a role in a pseudo package';
throws-like 'subset MY::Foo of Int', X::Comp, 'a subset in a pseudo package';
throws-like 'enum MY::Foo <a b>', X::Comp, 'an enum in a pseudo package';
