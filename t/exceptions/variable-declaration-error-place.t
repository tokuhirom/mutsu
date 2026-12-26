use Test;

# What a declaration of a variable is refused for: the message carries no type
# name, and the error points at the place rakudo names (#24339).

my @cases =
    # code, class, message, what is ahead of the error
    ('my $1 = 1', X::Syntax::Variable::Numeric, 'Cannot declare a numeric variable', 'my $1'),
    ('my @0', X::Syntax::Variable::Numeric, 'Cannot declare a numeric variable', 'my @0'),
    ('class A1 { has $1 }', X::Syntax::Variable::Numeric, 'Cannot declare a numeric variable',
        'class A1 { has $1'),
    ('my ($a, $0)', X::Syntax::Variable::Numeric, 'Cannot declare a numeric parameter', 'my ($a,'),
    ('my $<a> = 1', X::Syntax::Variable::Match, 'Cannot declare a match variable', 'my $<a>'),
    ('my %<a> = 1', X::Syntax::Variable::Match, 'Cannot declare a match variable', 'my %<a>'),
    ('my $::("foo")', X::Syntax::Variable::IndirectDeclaration,
        'Cannot declare a variable by indirect name (use a hash instead?)', 'my '),
    ('my $!foo = 1', X::Syntax::Variable::Twigil,
        q[Cannot use a '!' twigil on a 'my $!foo' variable.], 'my '),
    ('my $a(3) = 1', X::Syntax::Reserved,
        'The () shape syntax in variable declarations is reserved', 'my $a(3)'),
    ('my @a(3;4) = 1', X::Syntax::Reserved,
        'The () shape syntax in array declarations is reserved', 'my @a(3;4)'),
    ('my &a() = 1', X::Syntax::Reserved,
        'The () shape syntax in routine declarations is reserved (maybe use :() to declare a longname?)',
        'my &a()'),
    ('my $a[3]', X::Syntax::Reserved, 'The [] shape syntax with the $ sigil is reserved', 'my '),
    ('my @a{3}', X::Syntax::Reserved, 'The {} shape syntax with the @ sigil is reserved', 'my '),
    ('class A2 { has $.x[3] }', X::Syntax::Reserved,
        'The [] shape syntax with the $ sigil is reserved', 'class A2 { has '),
    ('my $a<b> = 1', X::Comp::NYI,
        'Shaped variable declarations not yet implemented. Sorry.', 'my $a<b>'),
    ('my foo = 1', X::Syntax::Malformed,
        'Malformed my (did you mean to declare a sigilless \foo or $foo?)', 'my foo'),
    ('my Int ($a, Str $b)', X::Syntax::Variable::ConflictingTypes,
        'Str not allowed here; variable list already declared with type Int', 'my Int ($a, Str '),
    ('my Int ($a, Int $b)', X::Syntax::Variable::ConflictingTypes,
        'Int not allowed here; variable list already declared with type Int', 'my Int ($a, Int '),
    ('role R1[Foo] { }', X::Parameter::InvalidType,
        q[Invalid typename 'Foo' in parameter declaration.], 'role R1['),
    ('role R2[Int, Foo] { }', X::Parameter::InvalidType,
        q[Invalid typename 'Foo' in parameter declaration.], 'role R2[Int,'),
    ('loop (1;2) { }', X::Syntax::Malformed,
        'Malformed loop spec (expected 3 semicolon-separated expressions but got 2)', 'loop (1;2'),
    ('loop (1;2;3 ;4) { }', X::Syntax::Malformed,
        'Malformed loop spec (expected 3 semicolon-separated expressions but got more)',
        'loop (1;2;3'),
    ('loop () { }', X::Syntax::Malformed,
        'Malformed loop spec (expected 3 semicolon-separated expressions)', 'loop ('),
    ;

plan 3 * @cases + 4;

for @cases -> ($code, $class, $message, $pre) {
    try EVAL $code;
    my $error = $!;
    isa-ok $error, $class, "class of: $code";
    is $error.message, $message, "message of: $code";
    is $error.pre, $pre, "place of: $code";
}

# These are declarations.
lives-ok { EVAL 'my @a[3]; my %h{Int}; my $x = 3; my $ = 1' }, 'shapes and key types';
lives-ok { EVAL 'class A3 { has Code %.b(Str); has @.c[2]; has %.d{Int} }' }, 'attributes';
lives-ok { EVAL 'my Int ($a, $b)' }, 'a typed list';
lives-ok { EVAL 'my &infix:<+++> = { 1 }; my $x:foo<a> = 1' }, 'extended names';
