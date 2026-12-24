use Test;

# After a type and `&&`, a call of a sub that is named like a statement
# keyword is still a call (#23521).

plan 6;

sub given($x) { "given $x" }
sub when($x) { "when $x" }
sub if($x) { "if $x" }

my %h = a => 1;

is 1 ~~ Int && given(2), 'given 2', 'given after a smartmatch';
is 1 ~~ Int && when(3), 'when 3', 'when after a smartmatch';
is 1 ~~ Int && if(4), 'if 4', 'if after a smartmatch';
is (%h ~~ Hash && given(5) && given(6)), 'given 6', 'in a chain';
is-deeply (Int && given(2)), Int, 'an undefined type stops the chain';
is (Int & Str).^name, 'Junction', 'a spaced & is the junction infix';
