use Test;

# `also is TRAIT` in a routine is a statement of its body (#23411).

plan 14;

my $also = Q[RakuAST::Statement::Also.new];
sub shape(Str $code) { $code.AST.raku }

ok shape('sub f { also is rw }').contains($also), 'a sub keeps the statement';
nok shape('sub f { also is rw }') ~~ /'traits' \s* '=>' .* 'body' \s* '=>'/,
    'its header has no trait';
ok shape('sub f { 1; also is rw; 2 }') ~~ /'IntLiteral.new(1)' .* 'Statement::Also' .* 'IntLiteral.new(2)'/,
    'in its place';
is shape('sub f { also is rw is raw; 2 }').comb($also).elems, 1, 'several traits are one statement';
ok shape('sub f { if 1 { also is rw } }') ~~ /'Statement::If' .* 'Statement::Also'/, 'in a nested block';
ok shape('class C { method f { also is rw; 2 } }').contains($also), 'in a method';
ok shape('my &g = sub { also is rw; 2 }').contains($also), 'in a sub literal';

is 'sub f is pure { 1; also is rw; 2 }'.AST.DEPARSE.trim, q:to/END/.trim, '.DEPARSE';
sub f is pure {
    1;
    also is rw;
    2
}
END

my $sub = 'sub f { my $x = 1; also is rw; $x }'.AST.EVAL;
ok $sub.rw, 'the tree runs with the trait';
my $both = 'sub { also is rw is pure; 2 }'.AST.EVAL;
ok $both.rw && $both.is-pure, 'with both of them';
ok 'sub f { if 1 { also is rw }; 2 }'.AST.EVAL.rw, 'with one of a nested block';
ok 'class D { method f { also is rw; 2 } }'.AST.EVAL.^lookup('f').rw, 'on a method';

sub several { { also is rw is pure }; 2 }
ok &several.rw && &several.is-pure, 'a nested statement with two traits';
my &hidden = sub { also is hidden-from-backtrace; 2 };
ok &hidden.is-hidden-from-backtrace, 'also is hidden-from-backtrace in a sub literal';
