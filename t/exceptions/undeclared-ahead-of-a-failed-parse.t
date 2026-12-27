use Test;

# rakudo judges a variable as it reads it, so one that is declared nowhere is
# reported ahead of whatever is wrong behind it (#25116).

plan 27;

sub refusal($code) {
    try EVAL $code;
    $!
}

for 'say $NAME; BEGIN die "x"', 'say $NAME; constant c = die "x"; 1', '{ say $NAME }; BEGIN die "x"',
    'sub f { $NAME }; BEGIN die "x"', 'say $NAME; say 1 2', 'say $NAME; foo(', 'say $NAME; "abc',
    'say $NAME }', 'my $x = $NAME; if 1 { say 1 2 }', 'say $NAME; my \t1 = 1; package t1 { }',
    'say $NAME; my $t2 = $t2', 'my $t3 = $t3; say $NAME', 'say $NAME; sub t4 { }; sub t4 { }',
    'self!foo; say $NAME' -> $code {
    my $written = $code.subst('NAME', 'nope');
    my $e = refusal($written);
    is $e.?symbol, '$nope', $written;
}

is refusal('say 1; say $nope; say 1 2').pre, 'say 1; say ', 'the place is that of the variable';
is refusal("say 1;\nsay \$nope;\nsay 1 2").line, 2, 'and so is the line';

# What the code can see is no such variable.
my $seen = 1;
for 'my $a = 1; say $a; say 1 2', '$seen; say 1 2', 'sub f($p) { $p }; say 1 2',
    'for 1 { $_ }; say 1 2', '{ $^x }; say 1 2', 'class A { has $.a; method m { $!a } }; say 1 2',
    '$*nope; say 1 2' -> $code {
    isnt refusal($code).^name, 'X::Undeclared', $code;
}

# An error ahead of the variable comes first.
is refusal('say 1 2; say $nope').^name, 'X::Syntax::Confused', 'two terms ahead of the variable';
isa-ok refusal('sub t5 { }; sub t5 { }; say $nope'), Exception, 'a routine declared twice ahead of it';
isnt refusal('my \t6 = 1; my \t6 = 2; say $nope').?symbol, '$nope', 'a name declared twice ahead of it';

{
    my $ran = run($*EXECUTABLE, '-e', 'say $nope; BEGIN die "x"', :out, :err);
    like $ran.err.slurp(:close), /'$nope' .* 'is not declared' .* 'say ' .* '$nope; BEGIN'/, 'in a program';
}
