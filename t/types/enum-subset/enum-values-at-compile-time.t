use Test;

# The values of an enum are computed while its unit compiles, and errors in
# them are compile-time errors (#25080).

sub output(Str:D $code) {
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err);
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    $out
}

plan 23;

is output('say 1; enum E (a => (say 5; 3))'), "5\n1\n", 'a value is computed before the mainline';
is output('say 1; enum E (a => die "q")'), '', 'a value that dies stops the compilation';

{
    my enum Q <<a "b c">>;
    is-deeply Q.enums.Hash, { a => 0, 'b c' => 1 }, 'a quoted word is one value';
    my enum P «:p(3) q "r s" t»;
    is-deeply P.enums.Hash, { p => 3, q => 4, 'r s' => 5, t => 6 }, 'behind a colonpair with a value';
}

throws-like 'enum E does Nope <a>', X::InvalidType, message => /"'Nope'"/, 'an unknown role ahead of the values';
throws-like 'my $x = 5; enum E (a => $x)', Exception,
    message => /'Using a type object as a value for an enum not yet implemented'/,
    'a variable that has no value yet';
throws-like 'my enum E (a => ($x; 3), b => 7)', Exception, 'an undeclared variable in a value';
throws-like 'my $x = 1; my enum E (a => (1; 3), b => 7)', Exception, message => /'List'/,
    'the type of a list value is List';

throws-like 'subset S of Int where * > 3 where * < 5', X::Syntax::Confused,
    message => /'Two terms in a row'/, 'a subset has one condition';
throws-like 'subset SA of Int; class A is SA { }', X::Inheritance::Unsupported,
    message => /'SA does not support inheritance, so A cannot inherit from it'/, 'a class cannot inherit from a subset';
throws-like 'package P { }; class AP is P { }', X::Inheritance::Unsupported, 'nor from a package';
throws-like 'module M { }; class AM is M { }', X::Inheritance::Unsupported, 'nor from a module';

subset T of Int;
throws-like { T.^base_type }, X::Method::NotFound, message => /"No such method 'base_type'"/,
    'an unknown metamethod of a subset';
throws-like { T.^base_type }, X::Method::NotFound, message => /'SubsetHOW'/, 'names its metaclass';
try T.^base_type;
nok $!.message.contains('X::Method'), 'and not the class of the exception';
is T.^refinee.^name, 'Int', 'a metamethod it has';

is output('constant x = 1; constant x = 2; say 1'), '', 'a constant declared twice is refused';
try EVAL 'constant x = 1; constant x = 2;';
isa-ok $!, X::Redeclaration, 'as a redeclaration';
like $!.gist, /'constant x = 2'/, 'and the message shows the second one';

is output('BEGIN say 5; say $nope'), "5\n", 'an undeclared variable behind a BEGIN';
is output('constant x = $nope.foo; say 1'), '', 'an undeclared variable in a constant';
is output('enum E (a => 1); enum F (a2 => a + 1); say F.enums<a2>'), "2\n", 'a value of an earlier enum';
is-deeply EVAL('enum Last (la => 1 + 1)'), Map.new((la => 2)), 'an EVAL that ends in an enum has its map';
