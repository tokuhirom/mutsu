use Test;

# A type, a term or an enum key `x` declares no variable `$x`.

plan 14;

sub refused($code, $what) {
    throws-like $code, X::Undeclared, $what, message => /'is not declared'/;
}

my $prog = $*EXECUTABLE;
sub unit-refused($code, $what) {
    my $proc = run $prog, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    ok $proc.err.slurp(:close).contains('is not declared'), $what;
}

unit-refused 'class Local { }; say $Local', 'a class';
unit-refused 'class A { my $x = do { my class Local { }; $Local } }', 'a class of a block';
unit-refused 'module M { }; say $M', 'a module';
unit-refused 'role R { }; { say $R }', 'a role';
unit-refused 'subset S of Int; say $S', 'a subset';
unit-refused 'class Local { }; $Local = 3', 'an assignment';
unit-refused 'constant c = 3; { say $c }', 'a constant';
unit-refused 'my \v = 3; say "$v"', 'a sigilless variable';
unit-refused 'enum E <aa bb>; say $aa', 'an enum key';
refused 'my \v = 3; say $v', 'in an EVAL';

class Local { }
{ my $Local = 3; is $Local, 3, 'a variable of its own' }
is (sub ($Local) { $Local })(4), 4, 'a parameter';
my \v = 3;
is (sub ($v) { $v + v })(4), 7, 'a parameter beside a term';
is ({ $^v + v })(5), 8, 'a placeholder beside a term';
