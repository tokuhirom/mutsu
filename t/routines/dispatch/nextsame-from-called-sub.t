use Test;

# `nextsame` in a sub that a multi candidate calls leaves that sub, not the
# candidate, on warm calls too (#23050).

plan 6;

sub defers() { nextsame }
multi sub f(Int:D $x) { defers(); 'int' }
multi sub f(Any $x) { 'any' }
is-deeply (f(1) for ^4).List, ('int' xx 4).List, 'the candidate goes on after the call';

sub defers-with() { nextwith('s') }
multi sub g(Int:D $x) { my $r = defers-with(); "int:$r" }
multi sub g(Any $x) { "any:$x" }
is-deeply (g(1) for ^4).List, ('int:any:s' xx 4).List,
    'nextwith makes the next candidate\'s value the value of the sub';

sub inner() { nextsame }
sub middle() { inner(); 'middle' }
multi sub h(Int:D $x) { middle() ~ '-int' }
multi sub h(Any $x) { 'any' }
is-deeply (h(1) for ^4).List, ('middle-int' xx 4).List, 'only the innermost sub is left';

sub typed(--> Int:D) { nextsame }
multi sub t(Int:D $x) { my $r = typed(); "int:$r" }
multi sub t(Any $x) { 'any' }
is-deeply ((try t(1)) // $!.^name for ^3).List, ('X::TypeCheck::Return' xx 3).List,
    'the value meets the declared return type of the sub';

multi sub k(Int:D $x) { nextsame; 'int' }
multi sub k(Any $x) { 'any' }
is-deeply (k(1) for ^4).List, ('any' xx 4).List, 'nextsame in the candidate itself leaves the candidate';

sub run-it(&c) { c(); 'not reached' }
sub outer-sub($x) { run-it({ return "ret$x" }); 'end' }
sub caller-sub($x) { outer-sub($x) ~ '!' }
is-deeply (caller-sub($_) for ^4).List, <ret0! ret1! ret2! ret3!>,
    'a block\'s return still passes the sub that runs the block';
