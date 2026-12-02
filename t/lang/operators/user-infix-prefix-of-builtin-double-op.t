use Test;

# #19921: a user-declared one-character infix (`&`, `|`, `^`, `%`) does not
# claim the first half of a longer built-in operator (`&&`, `||`, `^^`, `%%`,
# `^..`). Duckula's `multi sub infix:<&>` made every later `&&` in its file a
# parse error. Checked against rakudo.

plan 9;

class Q { has $.s }
multi sub infix:<&>(Q $a, Q $b) { Q.new(s => "{$a.s}&{$b.s}") }
multi sub infix:<|>(Q $a, Q $b) { Q.new(s => "{$a.s}|{$b.s}") }
multi sub infix:<^>(Q $a, Q $b) { Q.new(s => "{$a.s}^{$b.s}") }
multi sub infix:<%>(Q $a, Q $b) { Q.new(s => "{$a.s}%{$b.s}") }

my $w;
my $e = 1;
$w = $e if !$w.defined && $e.defined;
is $w, 1, '&& after a user infix:<&>';
is (0 || 5), 5, '|| after a user infix:<|>';
is (1 ^^ 0), 1, '^^ after a user infix:<^>';
ok 4 %% 2, '%% after a user infix:<%>';
is (1 ^.. 3).list, (2, 3), '^.. after a user infix:<^>';

my ($a, $b) = Q.new(s => 'a'), Q.new(s => 'b');
is ($a & $b).s, 'a&b', 'the user & itself still applies';
is ($a | $b).s, 'a|b', 'the user | itself still applies';
is ($a ^ $b).s, 'a^b', 'the user ^ itself still applies';
is ($a % $b).s, 'a%b', 'the user % itself still applies';
