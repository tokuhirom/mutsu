use Test;

# The argument of `is export` is a pair or a list of pairs, whose keys are the
# tags; it is read alike on every declaration.

plan 43;

use MONKEY-SEE-NO-EVAL;

lives-ok { EVAL $_ }, $_ for
    'sub f1() is export(:a<x>) { }',
    'sub f2() is export(a => 1, "b" => 2) { }',
    'sub f3() is export(:a :b) { }',
    'sub f4() is export((:a, :b)) { }',
    'sub f5() is export(|(:a, :b)) { }',
    'constant $t = (:a); sub f6() is export($t) { }',
    'constant T = |(:a, :b); class A is export(T) { }',
    'constant T = :a; our $x is export(T) = 3;',
    'role R is export() { }',
    'module M is export(:a) { }';

{
    module Tagged {
        sub one is export(one => 1) { 1 }
        our $two is export((:two, :three)) = 2;
    }
    import Tagged :one;
    is one(), 1, 'a tag written as a fat arrow';
    import Tagged :three;
    is $two, 2, 'a tag in a nested list';
}

for 'sub f() is export(foo) { }', 'class A is export(foo) { }', 'role R is export(foo) { }',
    'module M is export(foo) { }', 'our $x is export(foo) = 3;', 'constant c is export(foo) = 3;',
    'subset S of Int is export(foo);' -> $code {
    throws-like $code, X::Undeclared::Symbols, "an unknown name: $code";
}

for 'sub f() is export(&foo) { }', 'class A is export(&foo) { }', 'our $x is export(&foo) = 3;',
    'constant c is export(:a, &foo) = 3;', 'subset S of Int is export(&foo);' -> $code {
    throws-like $code, Exception, message => /'foo used at line 1'/, "an unknown routine: $code";
}

for 'sub f() is export("a") { }' => "'a' of type 'Str'",
    'sub f() is export<a> { }' => "'a' of type 'Str'",
    'class A is export(3) { }' => "'3' of type 'Int'",
    'class A is export(Int) { }' => "'(Int)' of type 'Int'",
    'sub f() is export(Int) { }' => "'(Int)' of type 'Int'",
    'role R is export("a") { }' => "'a' of type 'Str'",
    'constant c is export("a") = 3;' => "'a' of type 'Str'",
    'sub foo { }; sub f() is export(&foo) { }' => "'&foo' of type 'Sub'",
    'sub f() is export(&say) { }' => "'&say' of type 'Sub'",
    'class A is export<a> { }' => "'a' of type 'Str'" {
    throws-like .key, Exception, message => /"Invalid value {.value} in trait 'is export'"/, .key;
}

# Adjacent parentheses belong to the trait, including non-colonpair tags.
lives-ok { EVAL 'enum TaggedPair is export(tag => 1) <alpha beta>' }, 'fat arrow tag';
lives-ok { EVAL 'enum TaggedValue is export(:tag(1)) <gamma delta>' }, 'tag with a value';
throws-like 'enum BadTag is export(3) <bad>', Exception,
    message => /"Invalid value '3' of type 'Int'"/, 'a number is not a tag';
throws-like 'enum BareTag is export(badtag) <bad>', X::Comp::Group,
    message => /'&badtag used at line -1' .* 'badtag used at line 1'/,
    'the bare name has a trait lookup and a CHECK diagnostic';
{
    try EVAL 'enum UnknownTag is export(&missing) <one two>';
    my $error = $!;
    isa-ok $error, X::Comp::Group, 'both failures are reported';
    isa-ok $error.sorrows[0], X::Comp::AdHoc, 'the trait needs the compile-time value';
    is $error.sorrows[0].message, 'Could not find a compile-time-value for lexical &missing',
        'the missing lexical has its sigil';
    isa-ok $error.panic, X::Undeclared::Symbols, 'CHECK names the missing routine';
    like $error.panic.message, /'missing used at line 1'/, 'the routine has the source line';
}
