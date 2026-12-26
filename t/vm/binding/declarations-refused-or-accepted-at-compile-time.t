use Test;

# Declarations rakudo refuses or accepts while it compiles them (#24339). This
# file passes under both mutsu and raku.

plan 49;

# `is default(...)` on a native type
for 'has int $.b is default(3)', '$!b', 'int',
    'has int8 $!b is default(3) = 4', '$!b', 'int8',
    'has num $.b is default(3e0)', '$!b', 'num',
    'has str $.b is default("x")', '$!b', 'str',
    'has int $.b is default(Int)', '$!b', 'int',
    'has int @.b is default(3)', '@!b', 'int',
    'has int $.b is default', '$!b', 'int' -> $code, $name, $type {
    throws-like "my class A \{ $code \}", X::TypeCheck::Attribute::Default,
        "refused: $code", :$name, message => / "it expects: $type" $ /;
}
lives-ok { EVAL 'my class A { has int $.b is default(int) }' },
    'a native attribute takes its own type object';
for 'my int $b is default(3)', 'my num $b is default(3e0)', 'my byte $b is default(3)' -> $code {
    throws-like $code, X::Comp::Trait::NotOnNative, "refused: $code",
        message => "Can't use trait 'is default' on a native.";
}
throws-like 'if 0 { my int @b is default(3) }', X::Comp::Trait::NotOnNative,
    'refused for an array, in code that does not run',
    message => "Can't use trait 'is default' on a native array[int].";

# `is default` alone stands for `is default(True)`
{
    my class A { has $.b is default; has @.c is default; has $.d is default is rw }
    is-deeply A.new.b, True, 'is default without a value on a scalar attribute';
    is-deeply A.new.c[2], True, '... on an array attribute';
    my $a = A.new(d => 2);
    $a.d = Nil;
    is-deeply $a.d, True, '... which Nil restores';
    my class B { has $.b is default = 3 }
    is B.new.b, 3, '... and an initializer goes ahead of it';
}

# an undeclared type ahead of a list
for 'my foo (3)', 'my foo ()', 'our foo (3) = 4', 'my foo[Int] (3)', 'my Foo::Bar (3)',
    'my foo ($a) = 1', 'my foo (Int) = 1' -> $code {
    throws-like $code, Exception, "refused: $code", message => / "is not declared" /;
}

# a list behind a type is no coercion
{
    lives-ok { EVAL 'my Int () = 1' }, 'an empty list with a type';
    lives-ok { EVAL 'my Int (Int) = 1' }, 'a list of a type';
    dies-ok { EVAL 'my Int (Str) = 1' }, '... which its value has to fit';
    lives-ok { EVAL 'my class A { has Int () }' }, 'an empty list of attributes';
    my Int(Str) $x = "3";
    is-deeply $x, 3, 'tight behind the type it is a coercion';
}

# variables no code can name
{
    my ($a, @!) = 1, 2;
    is $a, 1, 'my ($a, @!)';
    my ($b, %!) = 1, 2, 3;
    is $b, 1, 'my ($b, %!)';
    my ($c, @/) = 1, 2;
    is $c, 1, 'my ($c, @/)';
    my ($d, %/) = 1, 2, 3;
    is $d, 1, 'my ($d, %/)';
    sub f(@!) { 3 }
    is f([1]), 3, 'sub f(@!)';
    sub g(%/) { 4 }
    is g({ a => 1 }), 4, 'sub g(%/)';
    is (-> @! { 5 })([1]), 5, '-> @! { }';
    is &f.signature.gist, '(@)', 'the parameter has no name';
}

# `@_` and `%_` in a list
is EVAL('my ($a, @_) = 1, 2; "$a @_[]"'), '1 2', 'my ($a, @_) in the mainline';
is EVAL('my ($a, %_) = 1, 2, 3; %_<2>'), 3, 'my ($a, %_) in the mainline';
is EVAL('if 1 { my ($a, @_) = 1, 2; "@_[]" }'), '2', '... in a block';
throws-like 'my (@_, @_) = 1, 2', X::Redeclaration, 'but not twice', symbol => '@_';

# `&?BLOCK` and `&?ROUTINE` in the default of an attribute
{
    my class A { has $.a = &?BLOCK; has $.r = &?ROUTINE.^name }
    is A.new.a.^name, 'Method', '&?BLOCK in the default of an attribute';
    is A.new.a.name, '', '... which has no name';
    is A.new.r, 'Method', '&?ROUTINE there';
    is EVAL('&?BLOCK.name'), '<unit>', 'the block of a unit is named';
    is { &?BLOCK.name }(), '', 'another block is not';
}

# the values of a native array
throws-like { my str @s = 1, 2 }, Exception,
    message => /^ 'This type cannot unbox to a native string: P6opaque, Int' /;
throws-like { my num @s = "a", 2 }, Exception,
    message => /^ 'This type cannot unbox to a native number: P6opaque, Str' /;
throws-like { my int @s[2] = "a", "b" }, Exception,
    message => /^ 'This type cannot unbox to a native integer: P6opaque, Str' /;

is Q[my class A { has $.b is default }].AST.DEPARSE.comb(/'is default' <-[;\n]>*/).join, 'is default',
    'the tree keeps `is default` without a value';
