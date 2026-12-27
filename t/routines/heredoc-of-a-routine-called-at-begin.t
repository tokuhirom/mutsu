use Test;

# The body of a heredoc is read when its line ends, so a routine that holds one
# cannot be called at BEGIN time from the same line (#24997). Every answer is
# the one of raku 2026.11.

plan 36;

sub premature($code, $what) {
    throws-like $code ~ "\n b\n END\n", X::Comp, message => /'Premature heredoc consumption'/, $what;
}

premature 'sub f { q:to/END/ }; BEGIN f; 1', 'a sub';
premature 'my sub f { q:to/END/ }; BEGIN f; 1', 'a my sub';
premature 'sub f { q:to/END/ }; BEGIN { 5; f }; 1', 'a sub, in a block';
premature 'sub f { qq:to/END/ }; BEGIN f; 1', 'an interpolating heredoc';
premature 'sub f { my $x = q:to/END/; 3 }; BEGIN f; 1', 'a heredoc in a statement before the last';
premature 'sub f { return q:to/END/ }; BEGIN f; 1', 'a returned heredoc';
premature 'sub f { if 1 { q:to/END/ } }; BEGIN f; 1', 'a branch that runs';
premature 'sub f { q:to/END/ }; sub g { f }; BEGIN g; 1', 'a sub that calls it';
premature 'class A { method m { q:to/END/ } }; BEGIN A.m; 1', 'a method';
premature 'sub f { q:to/END/ }; class A { BEGIN f; }; 1', 'a BEGIN in a class';
premature 'sub f { q:to/END/ }; my $x = BEGIN f; 1', 'a BEGIN as a term';
premature 'sub f { q:to/END/ }; BEGIN { my $x = &f; $x() }; 1', 'a sub through a variable';
premature 'sub f { q:to/END/ }; constant X = f; 1', 'a constant';
premature 'constant X = do { my $f = { q:to/END/ }; $f() }; 1', 'a constant that calls a block';
premature 'sub f { q:to/END/ }; sub g is DEPRECATED(f) { }; 1', 'a trait';
premature 'BEGIN { my $f = { q:to/END/ }; $f() }; 1', 'a block in a variable';
premature 'BEGIN { my &f = { q:to/END/ }; f() }; 1', 'a block in a & variable';
premature 'BEGIN { my $f = -> { q:to/END/ }; $f.() }; 1', 'a pointy block';
premature 'BEGIN { { q:to/END/ }() }; 1', 'a block called at once';
premature 'BEGIN { sub f { q:to/END/ }; f }; 1', 'a sub of the BEGIN';
premature 'BEGIN { (1,2).map({ q:to/END/ }).eager }; 1', 'the block of a map';

sub runs($code, $expected, $what) {
    is (EVAL $code), $expected, $what;
}

runs "sub f \{ q:to/END/ }; BEGIN f();\n b\n END\nf", "b\n", 'the line ends behind the BEGIN';
runs "sub f \{ q:to/END/ };\n b\n END\nBEGIN f; f", "b\n", 'the BEGIN is on a later line';
runs "sub f(\$x) \{ q:to/END/ if \$x }; BEGIN f(0); f(1)\n b\n END\n", "b\n", 'a modifier that is false';
runs "sub f \{ 1 ?? 2 !! q:to/END/ }; BEGIN f; f()\n b\n END\n", 2, 'the branch that does not run';
runs "sub f \{ 1 || q:to/END/ }; BEGIN f; f()\n b\n END\n", 1, 'the operand that does not run';
runs "BEGIN \{ if 0 \{ q:to/END/ } }; 7\n b\n END\n", 7, 'a false condition in the BEGIN';
runs "BEGIN \{ sub f \{ q:to/END/ } }; 7\n b\n END\n", 7, 'a sub that is not called';
runs "sub f \{ my \$x = \{ q:to/END/ }; 3 }; BEGIN f; f()\n b\n END\n", 3, 'a block that is not called';
runs "sub f \{ return 1; q:to/END/ }; BEGIN f; f()\n b\n END\n", 1, 'a heredoc behind a return';
runs "multi f(1) \{ q:to/END/ }; multi f(2) \{ 3 }; BEGIN f(2); f(1)\n b\n END\n", "b\n", 'another candidate';
runs "sub f \{ q:to/END/ }; BEGIN &f.arity; f()\n b\n END\n", "b\n", 'a sub that is only looked at';

# A variable that a body declares belongs to the scope the body is written in.
{
    my $v = 5;
    my $got = do { if True { qq:to/END/ } };
        a $v.fmt(my $fmt = "<%d>")
        END
    is $got ~ $fmt, "a <5>\n<%d>", 'a scalar declared in a method argument';
}
{
    my $w = 1;
    my $out = '';
    { my $v = 2; sub f { qq:to/END/ }; { $out = f() } }
        a $w.fmt(my $fmt = "<%d>")
        END
    is $out ~ $fmt, "a <1>\n<%d>", 'behind the block of a sub';
}
{
    my $v = 5;
    my $got = do { qq:to/END/ };
        a $v.fmt(my $fmt := "<%d>")
        END
    is $got ~ $fmt, "a <5>\n<%d>", 'a bound one';
}
{
    use MONKEY-SEE-NO-EVAL;
    my $code = "my \$v = 5; my \$got = do \{ qq:to/END/ };\n a \$v.fmt(my \$f := '<%d>')\n END\n\$got";
    is (EVAL $code.AST), "a <5>\n", 'a bound one, through the .AST of the program';
}
