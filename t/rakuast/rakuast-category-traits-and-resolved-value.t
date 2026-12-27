use Test;

# The methods RakuAST nodes got in rakudo 2026.12 (#24873), and what they rest
# on: `.AST` hands out a tree whose lookups are resolved.

plan 7;

sub find($node, $type) {
    return $node if $node.^name eq "RakuAST::$type";
    my $found;
    $node.visit-children(-> $child { $found //= find($child, $type) });
    $found
}

subtest 'category' => {
    plan 13;
    for '1 + 2'         => ('Infix', 'infix'),
        '1 [+] 2'       => ('BracketedInfix', 'infix'),
        '1 Z+ 2'        => ('MetaInfix::Zip', 'infix'),
        'my $a; $a = 2' => ('Assignment', 'infix'),
        '-1'            => ('Prefix', 'prefix'),
        '$_++'          => ('Postfix', 'postfix'),
        '$_»++'         => ('MetaPostfix::Hyper', 'postfix'),
        '$_.foo'        => ('Call::Method', 'postfix'),
        '$_[0]'         => ('Postcircumfix::ArrayIndex', 'postcircumfix'),
        '$_<a>'         => ('Postcircumfix::LiteralHashIndex', 'postcircumfix'),
        '(1)'           => ('Circumfix::Parentheses', 'circumfix')
        -> (:key($source), :value(($type, $category))) {
        is find($source.AST, $type).category, $category, "$source: $type";
    }
    dies-ok { find('[1]'.AST, 'Circumfix::ArrayComposer').category }, 'not an array composer';
    dies-ok { find('1 ?? 2 !! 3'.AST, 'Ternary').category }, 'not a ternary';
}

subtest 'num-traits' => {
    plan 12;
    for 'sub f1 is export is rw {}'     => ('Sub', 2),
        'sub f2 {}'                     => ('Sub', 0),
        'class C1 is Int {}'            => ('Class', 1),
        'sub f3($x is copy) {}'         => ('Parameter', 1),
        'my $x is default(3)'           => ('VarDeclaration::Simple', 1),
        'my $x'                         => ('VarDeclaration::Simple', 0),
        'my ($a, $b) is default(1)'     => ('VarDeclaration::Signature', 1),
        'constant c1 is export = 1'     => ('VarDeclaration::Constant', 1),
        'subset S1 of Int is export'    => ('Type::Subset', 2),
        'enum E1 <a b>'                 => ('Type::Enum', 2),
        'my token t1 is export { a }'   => ('TokenDeclaration', 1)
        -> (:key($source), :value(($type, $traits))) {
        is find($source.AST, $type).num-traits, $traits, $source;
    }
    dies-ok { find('1 + 2'.AST, 'Infix').num-traits }, 'an operator takes no traits';
}

subtest 'resolved-value of operators' => {
    plan 18;
    for '1 + 2'         => ('Infix', &infix:<+>),
        '1 <= 2'        => ('Infix', &infix:«<=»),
        '1 … 2'         => ('Infix', &infix:<...>),
        'my $a; $a = 2' => ('Assignment', &infix:<=>),
        '-1'            => ('Prefix', &prefix:<->),
        '$_++'          => ('Postfix', &postfix:<++>),
        '1⁵'            => ('Postfix::Power', &postfix:<ⁿ>),
        '$_[0]'         => ('Postcircumfix::ArrayIndex', &postcircumfix:<[ ]>),
        '$_[0;1]'       => ('Postcircumfix::ArrayIndex', &postcircumfix:<[; ]>),
        '$_{0;1}'       => ('Postcircumfix::HashIndex', &postcircumfix:<{; }>),
        '$_<a>'         => ('Postcircumfix::LiteralHashIndex', &postcircumfix:<{ }>),
        '[1]'           => ('Circumfix::ArrayComposer', &circumfix:<[ ]>),
        '{a => 1}'      => ('Circumfix::HashComposer', &circumfix:<{ }>)
        -> (:key($source), :value(($type, &operator))) {
        is find($source.AST, $type).resolved-value.name, &operator.name, $source;
    }
    is find('sub infix:<foo>($a, $b) { $a }; 1 foo 2'.AST, 'Infix').resolved-value.name,
        'infix:<foo>', 'an operator of the source';
    for 'Infix' => '1 ff 2', 'Call::Method' => '$_.foo', 'IntLiteral' => '1',
        'BracketedInfix' => '1 [+] 2' {
        dies-ok { find(.value.AST, .key).resolved-value }, "none for {.value}";
    }
}

subtest 'resolved-value of names' => {
    plan 12;
    for 'say(1)'                       => ('Call::Name', &say),
        '3.&say'                       => ('Call::NameAsMethod', &say),
        '&say'                         => ('Var::Lexical', &say),
        'pi'                           => ('Term::Name', pi),
        'True'                         => ('Term::Enum', True),
        'constant c2 = 3; c2 + 1'      => ('Term::Name', 3),
        'Int'                          => ('Type::Simple', Int),
        'X::AdHoc'                     => ('Type::Simple', X::AdHoc),
        'sub p1(Int $p) { $p }'        => ('Var::Lexical', Int)
        -> (:key($source), :value(($type, $value))) {
        is-deeply find($source.AST, $type).resolved-value, $value, $source;
    }
    is find('my sub f4 {}; f4()'.AST, 'Call::Name').resolved-value.name, 'f4',
        'a routine of the source';
    is find('my class C2 {}; C2'.AST, 'Type::Simple').resolved-value.^name, 'C2',
        'a class of the source';
    is find('subset S2 of Int'.AST, 'Type::Subset').resolved-value.^name, 'S2',
        'a subset declares its own value';
}

subtest 'a node without a resolution' => {
    plan 3;
    throws-like { find('1 ff 2'.AST, 'FlipFlop').resolved-value }, Exception,
        message => /'This element has not been resolved. Type: RakuAST::FlipFlop'/;
    throws-like { RakuAST::Infix.new('+').resolved-value }, Exception,
        message => /'This element has not been resolved. Type: RakuAST::Infix'/;
    nok RakuAST::Infix.new('+').is-resolved, 'a node built by hand is not resolved';
}

subtest 'resolving leaves the tree as it is written' => {
    plan 3;
    is 'role R1[$a] is export { }'.AST.EVAL.^name, 'R1', 'a role still declares itself';
    is find('-> Int $x { }'.AST, 'VarDeclaration::Simple').defined, True, 'a typed parameter';
    is 'my sub f5($x) { $x + 1 }; f5(2)'.AST.EVAL, 3, 'a resolved tree runs';
}

subtest 'circumfix routines as values' => {
    plan 6;
    is &circumfix:<[ ]>.name, 'circumfix:<[ ]>', '&circumfix:<[ ]>';
    is-deeply &circumfix:<[ ]>((1, 2)), [1, 2], 'called';
    is-deeply (1, 2).map(&circumfix:<[ ]>).List, ([1], [2]), 'passed on';
    is-deeply &circumfix:<{ }>((a => 1, b => 2)), {a => 1, b => 2}, '&circumfix:<{ }>';
    is-deeply circumfix:<{ }>((a => 1)), {a => 1}, 'called by name';
    is &circumfix:<:{ }>((1 => 2)).keys.head.^name, 'Int', '&circumfix:<:{ }>';
}
