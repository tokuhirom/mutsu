use Test;

# A `do if` branch holding a phaser yields the branch's value, and the
# phasers still run (#20847).

plan 9;

my $r = do if True { LEAVE {}; 5 };
is $r, 5, 'LEAVE in the then branch';

my @a = do if False { 1 } else { ENTER { }; 4 };
is-deeply @a, [4], 'ENTER in the else branch';

my $log = '';
my $v = do if 1 { ENTER { $log ~= 'E' }; LEAVE { $log ~= 'L' }; $log ~= 'B'; 7 };
is $v, 7, 'value with ENTER and LEAVE';
is $log, 'EBL', 'the phasers run around the branch';

my $w = do if 0 { 1 } elsif 1 { LEAVE { $log ~= '!' }; my $x = 3; $x * 2 } else { 0 };
is $w, 6, 'elsif branch with a phaser and a lexical';
is $log, 'EBL!', 'its LEAVE ran';

sub f($c) { if $c { LEAVE {}; 'yes' } else { FIRST {}; 'no' } }
is f(1) ~ f(0), 'yesno', 'routine tail if';

my @l = do for 1..3 { if $_ %% 2 { LEAVE {}; $_ * 10 } else { $_ } };
is-deeply @l, [1, 20, 3], 'if as a loop body value';

my $u = do unless False { ENTER {}; 'u' };
is $u, 'u', 'do unless';
