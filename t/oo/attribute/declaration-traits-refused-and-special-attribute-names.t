use v6;
use Test;

# Declarations rakudo refuses at compile time, and the few odd ones it takes.

sub refused($code, $message, $what = $code) {
    my $error;
    { EVAL "sub never-run \{ $code }; 1"; CATCH { default { $error = .message } } }
    like $error // 'no error', $message, $what;
}

# `has $!` and `has $/` name attributes; `$!` in a method is still the error.
{
    my class A { has $! = 5; has $/; method m { $! } }
    is A.^attributes.map(*.name).join(' '), '$!! $!/', 'has $! and has $/ declare attributes';
    is-deeply A.new.m, Nil, '$! in a method is the error variable';
}
refused 'class B { has $!; has $! }', /"already has an attribute named '\$!!'"/;
refused 'class B { has @! }', /"Cannot declare an anonymous 'has' scoped variable"/;
refused 'class B { has &! }', /"Cannot declare an anonymous 'has' scoped variable"/;
refused 'class B { has %! }', /'Unsupported use of %! variable'/;
refused 'class B { has $. }', /'Unsupported use of $. variable'/;

# A trait may not stand where the name or the block of a routine is due.
for 'sub is rw { 1 }', 'sub returns Int { 1 }', 'sub of Int { 1 }', 'method is rw { 1 }' -> $routine {
    refused "my \$f = $routine", /'Missing block'/;
}
is (sub () is rw { 7 })(), 7, 'a signature may come first';

# Representations.
{
    my class N is repr('P6int') { }
    is N.REPR, 'P6int', '.REPR reports the declared representation';
    my class M is repr<ReentrantMutex> { }
    is M.REPR, 'ReentrantMutex', '... whichever it is';
}
refused 'class C is repr("Foo") { }', /'Lookup by name of unknown REPR: Foo'/;
refused 'class C is repr { }', /'is repr(...) trait needs a parameter'/;
refused 'role C is repr { }', /'is repr(...) trait needs a parameter'/;
refused 'class C is repr($*FOO) { }', /'is repr(...) trait value must be known at compile time'/;
refused 'class C is repr("CStruct") { method m { } }',
    /'Class C has no attributes, which is illegal with the CStruct representation.'/;
refused 'module C is repr("P6int") { }', /"'module' does not support custom representations"/;

# Traits the declared type's metaobject has no method for.
refused 'module C is rw { }',             /"No such method 'set_rw'" .* 'ModuleHOW'/;
refused 'package C is hidden { }',        /"No such method 'set_hidden'" .* 'PackageHOW'/;
refused 'module C is Int { }',            /"No such method 'add_parent'" .* 'ModuleHOW'/;
refused 'class C is ctype("int") { }',    /"No such method 'set_ctype'" .* 'ClassHOW'/;
refused 'class C is ctype { }',           /"No such method 'set_ctype'" .* 'ClassHOW'/;
refused 'grammar C is unsigned { }',      /"No such method 'set_unsigned'" .* 'GrammarHOW'/;
refused 'role C is nativesize(8) { }',    /"No such method 'set_nativesize'" .* 'ParametricRoleHOW'/;
refused 'subset C of Int is rw',          /"No such method 'set_rw'" .* 'SubsetHOW'/;
refused 'enum C is hidden <a b>',         /"No such method 'set_hidden'" .* 'EnumHOW'/;
{
    my enum E is rw <e f>;
    is +f, 1, 'an enum may be marked rw';
    my class L { has $.x is leading_docs = 4 }
    is L.new.x, 4, 'an attribute may be marked leading_docs';
}

# `.AST` judges the traits of the code too.
dies-ok { 'sub f is foo { }'.AST }, '.AST refuses an unknown trait';
lives-ok { 'sub f is rw { }'.AST }, '.AST takes a known one';

# `use experimental` reaches the code its scope gives to EVAL.
dies-ok { EVAL 'sub f is cached { 5 }; f' }, 'is cached is refused without the pragma';
{
    use experimental :cached, :will-complain;
    is EVAL('sub f is cached { 5 }; f'), 5, 'use experimental :cached holds in EVAL';
    is EVAL(q[EVAL 'sub f is cached { 6 }; f']), 6, '... and in an EVAL in it';
    is EVAL('my $x will complain { "no" } = 3; $x'), 3, 'so does :will-complain';
}

# A trait may be applied twice; a parent may not be named twice.
{
    lives-ok {
        EVAL 'multi sub trait_mod:<is>(Mu:U $c, :$plain!) { }; class Twice is plain is plain { }'
    }, 'a type may carry one trait twice';
    dies-ok { EVAL 'class P { }; class Heir is P is P { }' }, '... but not one parent twice';
}

done-testing;
