use Test;

# `resolved-value` of variables and of the names a scope declares by itself,
# measured on rakudo 2026.12 (#24929).

plan 27;

sub find($node, $type) {
    my $found;
    $node.visit-children(-> $child {
        $found = $child if $child.^name eq "RakuAST::$type";
        $found = $_ with find($child, $type);
    });
    $found
}
sub looked-up($code, $type = 'Var::Lexical') { find($code.AST, $type) }

for 'my @a; @a', Array, 'my %a; %a', Hash, 'my Int @a; @a', Array[Int],
    'my str @a; @a', array[str], 'sub f(@a) { @a }', Array -> $code, $type {
    my $value := looked-up($code).resolved-value;
    ok $value.defined && $value.WHAT === $type, "$code: an instance";
    is $value.elems, 0, '... that is empty';
}
is-deeply looked-up('my $x is default(4); $x').resolved-value, 4, 'is default';
is-deeply looked-up('my $x is default("a"); $x').resolved-value, 'a', 'is default with a string';
is-deeply looked-up('my $x is default(4); $x').resolution.compile-time-value, 4,
    '... as compile-time-value of the declaration';
ok looked-up('my int $x; $x').resolved-value === Mu, 'a native scalar';
ok looked-up('my Int $x; $x').resolved-value === Int, 'a typed scalar';

sub shown($node) { ($node.is-resolved, $node.resolution.^name.subst('RakuAST::')) }
is-deeply shown(looked-up('$!')), (True, 'Declaration::External'), '$!';
is-deeply shown(looked-up('$?PACKAGE', 'Var::Compiler::Lookup')),
    (True, 'Declaration::External'), '$?PACKAGE outside a package';
is-deeply shown(looked-up('sub f { &?ROUTINE }', 'Var::Compiler::Routine')),
    (True, 'VarDeclaration::Implicit::Routine'), '&?ROUTINE';
is looked-up('$?BITS', 'Var::Compiler::Lookup').resolved-value, $?BITS, '$?BITS';
is looked-up('$?NL', 'Var::Compiler::Lookup').resolved-value, "\n", '$?NL';

my $self = looked-up('class AA { method m { self } }', 'Term::Self');
is-deeply shown($self), (True, 'VarDeclaration::Implicit::Self'), 'self';
is $self.resolution.name, 'self', '... names itself';

my $class = looked-up('class BB { method m { $?CLASS } }', 'Var::Compiler::Lookup');
is-deeply shown($class), (True, 'VarDeclaration::Implicit::Constant'), '$?CLASS';
is $class.resolved-value.^name, 'BB', '... is the class';
is looked-up('role CC { method m { $?ROLE } }', 'Var::Compiler::Lookup').resolved-value.^name,
    'CC', '$?ROLE';
is looked-up('module DD { $?PACKAGE }', 'Var::Compiler::Lookup').resolved-value.^name,
    'DD', '$?PACKAGE in a module';
ok looked-up('Nil', 'Type::Simple').resolved-value =:= Nil, 'Nil';
