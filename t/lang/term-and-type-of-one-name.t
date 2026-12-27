use Test;

# A scope cannot declare a term and a type of one name, and a subset or a class
# cannot be composed (#25098).

plan 25;

sub refusal($code) {
    try EVAL $code;
    $!
}

# A refused EVAL can leave names behind, so each has its own.
my $n = 0;
for 'my \NAME = 1; class NAME { }', 'class NAME { }; my \NAME = 1', 'my \NAME = 1; role NAME { }',
    'my \NAME = 1; enum NAME <a>', 'subset NAME; my \NAME = 1', 'module NAME { }; my \NAME = 1',
    'class NAME { }; constant NAME = 1', 'constant NAME = 1; class NAME { }',
    'my \NAME = class NAME { }' -> $code {
    my $name = "x{$n++}";
    like refusal($code.subst('NAME', $name, :g)).?message, /"Redeclaration of symbol '$name'"/, $code;
}

lives-ok { EVAL 'my \y1 = 1; { class y1 { } }' }, 'a type of an inner scope';
lives-ok { EVAL 'class y2 { }; { my \y2 = 1 }' }, 'a term of an inner scope';
lives-ok { EVAL 'my \y3 = 1; sub y3 { }' }, 'a routine has a sigil';

is refusal('my \x = 1; my Int \x = 2').pre, 'my \x = 1; my Int', 'the place of a second sigilless name';

for 'class', 'role' -> $kind {
    my ($S, $T) = <S T>.map: { $_ ~ $kind };
    my $e = refusal("subset $S; $kind A does $S \{ }");
    is $e.message, "$S is not composable, so A cannot compose it", "a subset as a role of a $kind";
    is $e.pre, "subset $S; $kind ", "at the name of the $kind";
    $e = refusal("subset $T; $kind B \{ also does $T }");
    is $e.message, "$T is not composable, so B cannot compose it", "also does in a $kind";
    is $e.pre, "subset $T; $kind B \{ ", "at the 'also'";
}

{
    my $e = refusal('class C { }; class D does C { }');
    is $e.message, 'C is not composable, so D cannot compose it', 'a class as a role';
    is $e.pre, 'class C { }; class ', 'at the name of the composing class';
}

sub compile-error($code) {
    run($*EXECUTABLE, '-e', $code, :out, :err).err.slurp(:close)
}

like compile-error('say $nope; use Nope'), /'$nope' .* 'is not declared'/,
    'an undeclared variable ahead of a missing module';
like compile-error('use Nope; say $nope'), /'Could not find Nope'/,
    'the module first when it is ahead';
