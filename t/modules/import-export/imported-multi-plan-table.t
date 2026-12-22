use v6;
use lib 't/lib';
use Test;
use ImpMultiPlan;

# A call of an imported multi family remembers the plan its dispatcher settled
# on (ADR-18580 Amendment 2). Each question is asked on a cold call and on calls
# that repeat its argument types. Identical under rakudo.

plan 30;

is (^4).map({ who($_) }).unique.join(','), 'who', 'callframe names the winner';
{
    my $*DYN = 0;
    my @seen = (^4).map({ $*DYN = $_; caller-dyn($_) });
    is @seen.join(','), '0,1,2,3', 'a dynamic variable is the one of this call';
}
for ^3 {
    try boom($_);
    ok $!.backtrace.Str ~~ /'sub boom'/, "the backtrace names the winner, call $_";
}
is (^4).map({ early($_) }).join(','), 'small,small,big,big', 'return leaves only the winner';
for ^3 -> $n {
    throws-like { badret($n) }, X::TypeCheck::Return, "the return type is checked, call $n";
}
is (^4).map({ w($_) }).join(','), 'other,other,w,w', 'a where clause decides per call';
is (w('a'), w(3), w('b')).join(','), 'str,w,str', 'argument types alternate';
is (^3).map({ called($_) }).join(','), 'int>any 0,int>any 1,int>any 2', 'callsame';
is (^3).map({ tail($_) }).join(','), 'any 0,any 1,any 2', 'nextsame';
is (^3).map({ with-other($_) }).join(','), 'int>any 10,int>any 11,int>any 12', 'callwith';
is (^3).map({ again($_) }).join(','), 's0,s1,s2', 'samewith';
is (^3).map({ named($_, k => $_ + 1) }).join(','), '0 k1,1 k2,2 k3', 'a named argument';
is (^3).map({ named('x', k => $_) }).join(','), 'str k0,str k1,str k2', 'the other candidate by name';

for ^2 -> $n { throws-like { w(1.5e0) }, X::Multi::NoMatch, "no candidate, call $n" }

counted(9) for ^3;
is $asked, 3, 'a where that accepts runs once per call';
for ^3 { try counted(1) }
is $asked, 6, 'and one that refuses runs once per call too';

is w(any(1, 3)).gist, 'any(other, w)', 'a Junction argument still autothreads';

{
    use ImpMultiPlanTwin;
    is (w(3), w(3)).join(','), 'twin,twin', "another module's family of the same name in a block";
    is (calls-own(3), calls-own(3)).join(','), 'twin,twin', "and that module's own calls";
}
is (w(3), w(3)).join(','), 'w,w', 'the outer import again after the block';

my @answers;
for ^4 {
    @answers.push: w(4);
    EVAL 'multi sub unrelated(Int $x) { $x }; unrelated(1)' if $_ == 1;
}
is @answers.join(','), 'w,w,w,w', 'a declaration by EVAL between two calls';

is (^300).map({ EVAL "\{ use ImpMultiPlan; w($_) }" }).unique.join(','), 'other,w',
    'a use repeated in an EVAL';

is w(5), 'w', 'before a wrap';
my $h = &w.wrap(-> |c { 'wrapped ' ~ callsame });
is w(5), 'wrapped w', 'a wrap of the import is seen';
&w.unwrap($h);
is w(5), 'w', 'and so is the unwrap';
