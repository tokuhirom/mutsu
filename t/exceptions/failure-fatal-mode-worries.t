use Test;

# In the scope of a `use fatal` a compile-time worry is a compile error (#23972).

plan 20;

sub error-of(Str $code) {
    my $error;
    {
        EVAL $code;
        CATCH { default { $error = $_ } }
    }
    $error
}

my $e = error-of 'use fatal; 1; my $a = 2';
ok $e ~~ X::Comp, 'a useless constant under "use fatal" does not compile';
is $e.message, 'Useless use of constant integer 1 in sink context', '... with the text of the worry';
ok error-of('1; use fatal; my $a = 2') ~~ X::Comp, 'a sink worry before the pragma counts too';
ok error-of('sub f { use fatal; 1; 2 }') ~~ X::Comp, 'in a routine that is not called';
ok error-of('use fatal; my &f = -> { 1; 2 }') ~~ X::Comp, 'a nested block inherits the pragma';
ok error-of('use fatal; { no fatal }; 1; my $a = 2') ~~ X::Comp, 'an inner "no fatal" ends with its block';

$e = error-of 'use fatal; my $x; my $x; 3';
ok $e ~~ X::Redeclaration, 'a variable declared twice';
is $e.symbol, '$x', '... names it';
ok error-of('use fatal; my $x is default(1) is default(2); 3') ~~ X::Comp, 'a trait given twice';

$e = error-of 'use fatal; 1; 7; my $a = 2';
ok $e ~~ X::Comp::Group, 'two errors are a group';
is $e.message, "Useless use of constant integer 1 in sink context\nUseless use of constant integer 7 in sink context",
    '... with both messages';
is $e.sorrows.elems, 1, '... the first is a sorrow';
is $e.panic.message, 'Useless use of constant integer 7 in sink context', '... the last the panic';

$e = error-of '{ use fatal; 1; my $a = 2 }; 3; my $b = 4';
ok $e ~~ X::Comp::Group, 'an error next to a worry is a group';
is $e.worries.elems, 1, '... which holds the worry';

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($out, $err)
}

my ($out, $err) = run-code '{ use fatal; 1; say 2 }; 3; say 4';
is $out, '', 'the program does not run';
ok $err.contains('===SORRY!===') && $err.contains('Other potential difficulties:'), 'the report lists the other worry';

($out, $err) = run-code 'use fatal; no fatal; 1; say 3';
is $out, "3\n", '"no fatal" leaves the worry a worry';
ok $err.contains('Potential difficulties:'), '... which is printed';

($out, $err) = run-code 'use fatal; no fatal; say (~1..3).elems';
is $out, "3\n", '... also one of the grammar';
