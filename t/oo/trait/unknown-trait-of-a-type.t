use v6;
use Test;

# A trait nothing takes on a type is taken for a parent, and a routine trait
# nothing takes is refused, both before the program runs (#24573).

plan 33;

sub refused(Str $code, Str $message) {
    my $proc = run $*EXECUTABLE, '-e', "say 'ran'; $code", :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ok $proc.exitcode && $out eq '' && $err.contains($message), $code
        or diag "out: $out err: $err";
}

for <required raw cached default nodal built open> -> $trait {
    refused "class C is $trait \{ }", "'C' cannot inherit from '$trait' because it is unknown.";
    refused "role R is $trait \{ }", "'R' cannot inherit from '$trait' because it is unknown.";
}

for (
    'class C is foo(1) { }',
    'class C is foo<a> { }',
    'class C is foo[1] { }',
    'class C { also is foo(1) }',
    'if 0 { class C is foo(1) { } }',
    'role C is foo(1) { }',
    'grammar C is foo(1) { }',
    'module C is foo { }',
    'package C is foo { }',
) -> $code {
    refused $code, "'C' cannot inherit from 'foo' because it is unknown.";
}
refused 'class C is Foo(1) { }', "'C' cannot inherit from 'Foo' because it is unknown.";

for 'sub f is readonly { }' => 'sub', 'class A { method f is readonly { } }' => 'method',
    'token f is readonly { a }' => 'regex' {
    refused .key, "Can't use unknown trait 'is' -> 'readonly' in {.value} declaration.";
}

# The program's own handlers and types take these names.
my @seen;
{
    multi sub trait_mod:<is>(Mu:U $type, :$required!) { @seen.push: "required $required" }
    multi sub trait_mod:<is>(Mu:U $type, :$Marked!) { @seen.push: "Marked $Marked" }
    my class A is required { }
    my class B is required(5) { }
    my role R is required { }
    my class D is Marked(3) { }
    my grammar G is Marked(4) { }
    is-deeply @seen, ['required True', 'required 5', 'required True', 'Marked 3', 'Marked 4'],
        'own handlers of the names';
}
{
    my class raw { method m { 7 } }
    my class C is raw { }
    is C.m, 7, 'a class named raw is a parent';
}

lives-ok { EVAL 'unit grammar UG is export;' }, 'unit grammar is export';
lives-ok { EVAL 'unit grammar UH is rw is hidden is repr("P6opaque");' }, 'unit grammar with traits';
throws-like 'unit class UC is foo;', X::Inheritance::UnknownParent, 'unit class is foo';
throws-like 'unit class UD is foo(1);', X::Inheritance::UnknownParent, 'unit class is foo(1)';
