use v6;
use Test;

# A block that writes an outer variable writes the one it was written under,
# not a variable of the same name in the routine that pulls the sequence.

plan 11;

my $n = 9;
sub mapped { (^2).map({ $n = 1; 1 }) }
sub grepped { (^2).grep({ $n = 2; True }) }
sub first-one { (^2).first({ $n = 3; True }) }

sub pull(&code) { my $n = 3; my @a = code().list; $n }
is pull(&mapped), 3, '.map leaves the variable of the puller';
is $n, 1, 'and writes its own';
is pull(&grepped), 3, '.grep leaves the variable of the puller';
is $n, 2, 'and writes its own';
is pull(&first-one), 3, '.first leaves the variable of the puller';
is $n, 3, 'and writes its own';

# The puller's variable of that name may be read-only.
sub pull-readonly($n, &code) { my @a = code().list; "$n @a[]" }
sub own-variable { my $n = 5; (^2).map({ $n = $_; $n + 10 }) }
is pull-readonly(3, &own-variable), '3 10 11', 'a read-only variable of the puller';
sub own-gather { my $n = 5; gather { $n = 7; take $n } }
is pull-readonly(3, &own-gather), '3 7', 'the same for gather';

my $sum = 0;
(1, 2, 3).map({ $sum += $_ }).eager;
is $sum, 6, 'a write to a variable of the running code arrives';
sub total(*@v) { my $t = 0; @v.map({ $t += $_ }).eager; $t }
is total(1, 2, 3), 6, 'also inside a routine';
sub nested { my $t = 0; (^2).map({ (^2).map({ $t++ }).eager }).eager; $t }
is nested(), 4, 'and from a nested block';
