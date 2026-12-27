use Test;

# Where a compile-time error about a type name points (#24339).
plan 30;

# The excerpt around the position, `<HERE>` in it.
sub place(Str $code) {
    try EVAL $code;
    $!.gist.lines.grep(*.starts-with('------> ')).map(*.substr(8)).join('|')
}

is place('class A { trusts U }'), 'class A { trusts U<HERE> }', 'trusts';
is place('class A { trusts B::C }'), 'class A { trusts B::C<HERE> }', 'trusts of a compound name';
is place('class A does R { }'), 'class A does R<HERE> { }', 'does';
is place('class A does R[Int] { }'), 'class A does R<HERE>[Int] { }', 'does with an argument';
is place('class A { also does R; }'), 'class A { also does R<HERE>; }', 'also does';
is place('role A does R { }'), 'role A does R<HERE> { }', 'does of a role';
is place('sub f() returns Foo { }'), 'sub f() returns Foo<HERE> { }', 'returns';
is place('sub f() of Foo { }'), 'sub f() of Foo<HERE> { }', 'of';
is place('sub f(--> Foo) { }'), 'sub f(--> Foo<HERE>) { }', '-->';
is place('my subset S of Foo; 1'), 'my subset S of Foo<HERE>; 1', 'subset';

is place('sub f(Foo $x) { }'), 'sub f(<HERE>Foo $x) { }', 'the first parameter';
is place('sub f($a, Foo $x) { }'), 'sub f($a,<HERE> Foo $x) { }', 'a later parameter';
is place('class A { method m(Foo:D: $y) { } }'), 'class A { method m(<HERE>Foo:D: $y) { } }', 'an invocant';
is place('my $f = -> Foo $x { }'), 'my $f = -><HERE> Foo $x { }', 'a pointy block';

is place('my Foo $x'), 'my Foo<HERE> $x|my<HERE> Foo $x', 'my';
is place('class A { has Foo $.a }'), 'class A { has Foo<HERE> $.a }|class A { has<HERE> Foo $.a }', 'has';

is place("# does R\nsay 1;\nclass A does R \{ }"), 'class A does R<HERE> { }', 'on a later line';
{
    try EVAL "my \$a = 1;\nclass A \{ trusts U }";
    is $!.line, 2, '.line';
}

my $role = 'role R { method m {...} }' ~ "\n";
is place($role ~ 'class A does R { }'), 'class <HERE>A does R { }', 'a method the class lacks';
is place($role ~ 'my $x = class { also does R }'), 'my $x = class <HERE>{ also does R }', 'of an anonymous class';
is place("role P \{ method m \{ } }; role Q \{ method m \{ } };\nclass A does P does Q \{ }"),
    'class <HERE>A does P does Q { }', 'a method of two roles';

is place('class A { has Int $.a = X::AdHoc }'), 'class A { has Int <HERE>$.a = X::AdHoc }',
    'an exception class as the default of an Int';
lives-ok { EVAL 'class B { has Exception $.a = X::AdHoc }' }, 'but it fits an Exception';

{
    try EVAL 'sub f(Int $x) { }; f("a"); f("b")';
    is $!.gist.lines.head, '===SORRY!===', 'several errors: a heading without a file';
}

is place('my $x = $x'), 'my <HERE>$x = $x', 'a variable in its own initializer';
is place('my Int $x = $x + 1'), 'my Int <HERE>$x = $x + 1', '... typed';
is place('my $y = 3; my $x = $y + $x'), 'my $y = 3; my <HERE>$x = $y + $x', '... behind another one';
is place('my $x = 5; { my $x = $x }'), 'my $x = 5; { my <HERE>$x = $x }', '... that hides an outer one';
is place('sub f { my @x = 1, @x }'), 'sub f { my <HERE>@x = 1, @x }', '... an array in a sub';
is place('say (my $x = $x)'), 'say (my <HERE>$x = $x)', '... in an expression';
