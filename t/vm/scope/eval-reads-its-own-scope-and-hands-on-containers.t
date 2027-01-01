use Test;

plan 24;

# An EVAL reads the variables its code can see, not a caller's of the same
# name, and hands on their containers. Each line is a program of its own: the
# file's variables are what it is about.

sub prints($code, $expected) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close).lines.join('~'), $expected, $code;
}

prints 'my $q="top"; sub f { EVAL q/$q/ }; { my $q="blk"; say f }',
    'top';
prints 'my $q="top"; sub f { EVAL(q/$q/) = 5 }; { my $q="blk"; f; say $q }; say $q',
    'blk~5';
prints 'my $q="top"; sub f { EVAL q/$q = 5/ }; { my $q="blk"; say f; say $q }; say $q',
    '5~blk~5';
prints 'my $q="top"; sub f { EVAL q/$q = 5; $q/ }; { my $q="blk"; say f; say $q }; say $q',
    '5~blk~5';
prints 'my $E=50; sub s { EVAL q/my $E = 3; $E/ }; say s; say $E; say s',
    '3~50~3';
prints 'my $e=50; sub s { EVAL q/my $e = 3; $e/ }; say s; say $e',
    '3~50';
prints 'my $e=50; sub s { EVAL q/my $e = 3; $e++; $e/ }; say s; say $e',
    '4~50';
prints 'my $e=50; sub s { EVAL q/$e/ }; EVAL q/$e = 4; $e/; say s; say $e',
    '4~4';
prints 'my $e=50; { my $e = 3; EVAL q/$e/; $e++; say EVAL q/$e/ }; say $e',
    '4~50';
prints 'say EVAL q/Array[Int]/; say EVAL q/Hash[Int,Str]/',
    '(Array[Int])~(Hash[Int,Str])';
prints 'say EVAL q/Array[Any]/',
    '(Array[Any])';
prints 'my $x = "T"; package P { my $x = "P"; my $c = { my $x = 1; our sub f { EVAL q[$x] } } }; say P::f().raku; say $x',
    'Any~T';
prints 'constant $x = 5; { my $x = 1; say in-eval() }; sub in-eval { EVAL \'$x\' }',
    '5';
prints 'sub f { my $x = 1; my $r = { EVAL q/$x/ }; $x = 2; $r() }; my $x = 9; say f',
    '2';
prints 'my $x = 9; sub f($x) { EVAL q/$x/ }; say f(3); say $x',
    '3~9';
prints 'my $x = 9; sub f($x is copy) { EVAL(q/$x/) = 4; $x }; say f(3); say $x',
    '4~9';
prints 'my $x = 9; my @r = (1,2).map: { my $x = $_; EVAL q/$x/ }; say @r, $x',
    '[1 2]9';
prints 'my $x = (1,2); sub f { EVAL q/$x/ }; { my $x = (3,4); say f }; f; say $x',
    '(1 2)~(1 2)';
prints 'my $x = "a"; sub f is rw { EVAL q/$x/ }; { my $x = "a"; f() = 5; say $x }; say $x',
    'a~5';
prints 'my $v = "s".lc; sub f { say EVAL(\'my $v = 8; $v\'); 1 }; {  f; say $v }; say $v',
    '8~s~s';
prints 'my $v = 1; sub f { EVAL(\'if 1 { $v }\') = 5; 1 }; { my $v = 9; f; say $v }; say $v',
    '9~5';
prints 'my $v = 1; sub f { say EVAL(\'{ $v }()\'); 1 }; { my $v = 9; f; say $v }; say $v',
    '1~9~1';
prints 'my $v; sub f { say EVAL(\'$v = 7\'); 1 }; { my $v = [9]; f; say $v }; say $v',
    '7~[9]~7';
prints 'my $v = 1; sub f { say EVAL(\'($v)\'); 1 }; {  f; say $v }; say $v',
    '1~1~1';
