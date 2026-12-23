use Test;
use experimental :rakuast;

# `Str.AST` compiles its string: a name nothing declares is an error there, as
# it is for `EVAL`. The string does not see the caller's operators.

plan 24;

sub refused(Str $source) { try $source.AST; $! }

is refused('nosuch(1)').^name, 'X::Undeclared::Symbols', 'an undeclared routine';
is refused('zz').^name, 'X::Undeclared::Symbols', 'an undeclared term';
is refused('NoSuch.new').^name, 'X::Undeclared::Symbols', 'an undeclared type';
is refused('sub f { nosuch(1) }').^name, 'X::Undeclared::Symbols', 'in a routine body';
is refused('$zork').^name, 'X::Undeclared', 'an undeclared variable';
like refused('nosuch(1); other(2)').message, /'Undeclared routines:' .* nosuch .* other/,
    'both routines are listed';

sub postfix:<!>($n) { 7 }
sub prefix:<ZZ>($n) { 8 }
is refused('3!').^name, 'X::Syntax::Confused', "the caller's postfix is not seen";
is refused('3! + 1').^name, 'X::Comp::AdHoc', "... nor before an infix";
is refused('ZZ 1').^name, 'X::Undeclared::Symbols', "the caller's prefix is not seen";
is '3!'.EVAL, 7, 'EVAL sees the postfix';
is 'ZZ 1'.EVAL, 8, 'EVAL sees the prefix';

sub known($a) { $a }
constant KNOWN = 3;
class Known { }
my $var = 1;
my &code = -> $x { $x };
for 'known(1)', 'known 1', 'KNOWN + 1', 'Known.new', '$var + 1', 'code(1)', 'ok(1)' {
    ok .AST ~~ RakuAST::StatementList, "$_ names what the caller declares";
}
ok 'f(2); sub f($x) { $x }'.AST ~~ RakuAST::StatementList, 'a routine declared later';
ok 'sub postfix:<¤>($n) { 1 }; 3¤'.AST ~~ RakuAST::StatementList, 'an operator of the string';
ok 'class C { method m { self } }; C.new.m'.AST ~~ RakuAST::StatementList, 'a class of the string';

# The worries of the string's compile go to standard error.
sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', "use experimental :rakuast; $code", :out, :err;
    $proc.err.slurp(:close)
}
like worries('my $a = "1+2;3".AST'), /'Useless use of 1+2 in sink context' \s+ 'at EVAL_0:1'/,
    'a sunk expression warns';
is worries('my $a = "1;2".EVAL; my $b = "3".AST').comb('Useless use').elems, 1,
    'the last statement does not';
is worries('my $a = "my \$x = 1; \$x = 2; 3".AST'), '', 'nor does an assignment';
