# A parameter's default and `where` clause see the parameter itself and those to
# its left; a name declared further right is not in scope yet (#25534).
use Test;

plan 5;

subtest 'a later parameter is an undeclared variable' => {
    my @programs =
        'sub f($t, :$b = $a, :$a = 1) { $b }',
        'sub f($b = $a, $a = 1) { $b }',
        'sub f($b = $a.abs, :$a = 1) { $b }',
        'sub f($b = { $a }, :$a = 1) { $b() }',
        'sub f($b = "x$a", :$a = 1) { $b }',
        'sub f($b = do { $a }, $a = 2) { $b }',
        'sub f($b = ($a = 3), $a = 1) { $b }',
        'sub f($b = $a, :a($a) = 1) { $b }',
        'sub f($b = $a, $c = $a, $a = 1) { $b }',
        'sub f($b where $a, $a = 1) { $b }',
        'sub f($b where { $_ > $a }, $a = 1) { $b }',
        'sub f([$x, $y = $a], $a = 1) { $y }',
        'sub f(@b[$a], $a = 1) { 1 }',
        '-> $b = $a, $a = 1 { $b }',
        'sub ($b = $a, $a = 1) { $b }',
        'class { method m($b = $a, :$a = 1) { $b } }',
        'multi f($b = $a, $a = 1) { $b }',
        'proto f($b = $a, $a = 1) {*}',
        'grammar { token TOP($b = $a, $a = 1) { x } }',
        'role R25534[$b = $a, $a = 1] { }',
        'for 1 -> $b, $c = $a, $a = 3 { $c }',
        ;
    plan @programs + 2;
    throws-like $_, X::Undeclared, $_, symbol => '$a' for @programs;
    throws-like 'sub f($b = @a, @a = (1,)) { $b }', X::Undeclared, 'an array', symbol => '@a';
    throws-like 'sub f($b = %h<a>, *%h) { $b }', X::Undeclared, 'a slurpy hash', symbol => '%h';
}

subtest 'a later parameter may not declare what an earlier one has read' => {
    my @programs =
        'sub f($b = $a, $a = 1) { $b }',
        'sub f(:$b = $a, :$a = 1) { $b }',
        'sub f($b = $a + 1, $a = 1) { $b }',
        'sub f($b = "x$a", $a = 1) { $b }',
        'sub f($b = [$a], $a = 1) { $b }',
        'sub f($b = (1 if $a), $a = 1) { $b }',
        'sub f($b = * + $a, $a = 1) { $b }',
        'sub f($b = $a++, $a = 1) { $b }',
        'sub f($b = $a, :x($a) = 1) { $b }',
        'sub f($b = $a, [$a] = [1]) { $b }',
        'sub f([$x, $b = $a, $a = 1]) { $b }',
        'sub f($b where $a, $a) { $b }',
        '-> $b = $a, $a = 1 { $b }',
        'class { method m($b = $a, $a = 1) { $b } }',
        'grammar { token TOP($b = $a, $a = 1) { x } }',
        'for 1 -> $b, $c = $a, $a = 3 { $c }',
        'sub f($b = $a) { my $a = 5; $b }',
        ;
    plan @programs + 4;
    throws-like 'my $a = 5; ' ~ $_, X::Redeclaration::Outer, $_, symbol => '$a' for @programs;
    throws-like 'my @a = 5; sub f($b = @a[0], *@a) { $b }', X::Redeclaration::Outer,
        'an array', symbol => '@a';
    throws-like 'sub f($b = &c, &c = { 5 }) { $b }', X::Redeclaration::Outer,
        'a routine, also one that is declared nowhere', symbol => '&c';
    throws-like 'sub f([$x] = [$x]) { $x }', X::Redeclaration::Outer,
        'so is a variable that its own signature declares', symbol => '$x';
    throws-like 'sub f(@a [$x, *@r] = $x) { $x }', X::Redeclaration::Outer,
        'also behind a name', symbol => '$x';
}

subtest 'the place of the errors' => {
    plan 2;
    try EVAL 'sub f($t, :$b = $a, :$a = 1) { $b }';
    is $!.pre, 'sub f($t, :$b =', 'where the variable is read';
    try EVAL 'my $a = 5; sub f(:$b = $a, :$a = 1) { $b }';
    is $!.pre, 'my $a = 5; sub f(:$b = $a, :', 'where it is declared';
}

subtest 'what a default may read' => {
    plan 15;
    sub earlier($a, $b = $a, $c = $b) { $c }
    is earlier(3), 3, 'an earlier parameter';
    sub itself($a = $a) { $a }
    is itself().raku, 'Any', 'itself, still unset';
    my $own = 'outer';
    sub renamed(:o(:$own) = $own // 'undef') { $own }
    is renamed(), 'undef', 'the variable of a renamed one';
    sub renamed-twice(:o(:p(:$own)) = $own // 3, :$q = $own) { $q }
    is renamed-twice(), 3, '... of a parameter with two names';
    sub inner([$x, $y = $x], $z = $y) { $z }
    is inner([1]), 1, 'a variable of an earlier signature';
    sub own-where($b where $b > 1) { $b }
    is own-where(3), 3, 'itself in a where clause';
    sub block($a, $b = do { my $q = $a; $q }) { $b }
    is block(3), 3, 'a variable of its own block';
    sub same-name($b = -> $a { $a }, $a = 2) { $b(8) }
    is same-name(), 8, 'the parameter of a block, named as a later one';
    sub nested($b = (sub { my $q = 1; $q })(), $q = 4) { $b }
    is nested(), 1, 'the variable of a routine, named as a later one';
    sub loop-name($b = (for 1..2 -> $z { $z }), $z = 4) { $b }
    is-deeply loop-name().List, (1, 2), 'the variable of a loop, named as a later one';
    my $y = 1;
    sub sigilless($x = $y, \y = 5) { $x }
    is sigilless(), 1, 'an enclosing $y ahead of a term y';
    sub other-sigil($x = $y, *%y) { $x }
    is other-sigil(), 1, '... and ahead of a %y';
    class A { has $!y = 2; method m($x = $!y, $y = 5) { $x } }
    is A.new.m, 2, 'an attribute named as a later parameter';
    sub capture($x, |c) { c.elems }
    is capture(1, 2), 1, 'a capture';
    sub typed(::T $x, T $z = $x) { $z }
    is typed(3), 3, 'a parameter of a captured type';
}

subtest 'a block of an enclosing variable is a code object of its own' => {
    plan 3;
    lives-ok { EVAL 'my $a = 1; sub f($b = { $a }, $a = 5) { }' }, 'a block';
    lives-ok { EVAL 'my $a = 1; sub f($b = do { $a }, $a = 5) { }' }, 'a do block';
    lives-ok { EVAL 'my $a = 1; sub f($b where { $b == $a }, $a = 5) { }' }, 'a where block';
}
