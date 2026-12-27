use Test;

# An undeclared variable in a block that does not parse is reported ahead of
# the error behind it, and a signature names its mistake (#25116).

plan 35;

sub refusal($code) {
    try EVAL $code;
    $!
}

for '{ say $NAME; 1 2 }', '{ say $NAME; BEGIN die "x" }', 'sub f { say $NAME; 1 2 }',
    'if 1 { say $NAME; foo( }', 'for 1 { { say $NAME }; 1 2 }', '{ { say $NAME; 1 2 } }',
    'class U1 { has $!x; say $NAME; BEGIN die "x" }', 'my $f = { $NAME; 1 2 }',
    '-> $x { $x; $NAME; 1 2 }' -> $code {
    my $written = $code.subst('NAME', 'nope');
    is refusal($written).?symbol, '$nope', $written;
}

my $seen = 1;
for 'sub f($p) { $p; 1 2 }', '-> $x { say $x; 1 2 }', 'for 1 -> $i { say $i; 1 2 }',
    'if 1 -> $c { $c; 1 2 }', 'sub f(:$n, *@r) { $n; @r; 1 2 }', '{ $seen; 1 2 }',
    '{ $^x; 1 2 }', 'sub f { @_; 1 2 }', 'my $y = 1; { $y; 1 2 }', '{ my $z = 1; { $z; 1 2 } }',
    'class U2 { has $.a; method m { $!a; 1 2 } }', 'for 1 { $_; $/; $!; 1 2 }',
    'given 1 { my %h = a => 1; %h; 1 2 }' -> $code {
    isnt refusal($code).^name, 'X::Undeclared', $code;
}

is refusal('sub f(5 6) { }').^name, 'X::Parameter::MultipleTypeConstraints', 'two literals in one parameter';
is refusal('-> $x, 5 "a" { }').^name, 'X::Parameter::MultipleTypeConstraints', 'in a pointy block';
is refusal('-> $y, -> $x { }').?what, 'parameter', 'a pointy block behind a comma';
is refusal('for 1 -> $y, -> $x { }').?what, 'parameter', 'in the block of a loop';
is refusal('my ($a, -> $x) = 1').?what, 'parameter', 'in a declared list';
is refusal(':($a, -> $x)').?what, 'parameter', 'in a signature literal';
for '-> -> $x { }', 'for 1 -> -> $x { }', 'if 1 -> -> $x { }', ':(-> $x)', '-> , { }' {
    like refusal($_).message, /'Missing block'/, $_;
}
lives-ok { EVAL '-> + { }; -> $x, + { }' }, 'an anonymous slurpy ends at the block';
is (-> + { 5 })(1, 2), 5, 'and takes any arguments';
