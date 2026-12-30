use Test;

# What an `augment` cannot extend is refused while the program is compiled,
# with the exception that names it (#25235).

plan 53;

sub refused($code, $class, $message, $what) {
    my $*RAN = False;
    try EVAL "use MONKEY-TYPING; \$*RAN = True; $code";
    is $!.^name, $class, "$what: the exception";
    is $!.message, $message, "$what: the message";
    nok $*RAN, "$what: nothing ran" if $what.starts-with('no');
}

refused 'augment class NoSuch { }', 'X::Augment::NoSuchType',
    'You tried to augment class NoSuch, but it does not exist', 'no class';
refused 'augment grammar NoSuch { }', 'X::Augment::NoSuchType',
    'You tried to augment grammar NoSuch, but it does not exist', 'no grammar';
refused 'augment role NoSuch { }', 'X::Augment::NoSuchType',
    'You tried to augment role NoSuch, but it does not exist', 'no role';
refused 'augment module NoSuch { }', 'X::Augment::NoSuchType',
    'You tried to augment module NoSuch, but it does not exist', 'no module';

refused 'role R { }; augment class R { }', 'X::Syntax::Augment::Illegal',
    'Cannot augment R because it is closed', 'a role';
refused 'subset S of Int; augment class S { }', 'X::Syntax::Augment::Illegal',
    'Cannot augment S because it is closed', 'a subset';
refused 'package P { }; augment package P { }', 'X::Syntax::Augment::Illegal',
    'Cannot augment P because it is closed', 'a package';
for <Real Positional Iterator Buf UInt int> -> $type {
    refused "augment class $type \{ }", 'X::Syntax::Augment::Illegal',
        "Cannot augment $type because it is closed", "the core's $type";
}
refused 'class C { }; augment role C { }', 'X::Redeclaration',
    "Redeclaration of symbol 'C'.", 'a class as a role';

refused 'augment enum E <a b>', 'X::Declaration::Scope',
    "Cannot use 'augment' with enum declaration", 'an enum declaration';
refused 'augment sub f { }', 'X::Declaration::Scope',
    "Cannot use 'augment' with sub declaration", 'a sub declaration';
refused 'augment $x', 'X::Declaration::Scope',
    "Cannot use 'augment' with variable declaration", 'a variable';
refused 'augment Int { }', 'X::Syntax::Malformed', 'Malformed augment', 'no declarator';

{
    try EVAL 'use MONKEY-TYPING; class Twice { method m { } }; augment class Twice { method m { } }';
    isa-ok $!, X::Method::Duplicate, 'a method the class has';
    does-ok $!, X::Comp, 'it is an error of the compile';
    is $!.method, 'm', 'it names the method';
}

for <ObjAt Signature Parameter Uni SetHash Grammar Attribute> -> $type {
    lives-ok { EVAL "use MONKEY-TYPING; augment class $type \{ method added-to-core \{ 3 } }; 1" },
        "$type can be augmented";
}
is 3.WHICH.added-to-core, 3, 'a method added to ObjAt';
is (:($x)).added-to-core, 3, 'a method added to Signature';
