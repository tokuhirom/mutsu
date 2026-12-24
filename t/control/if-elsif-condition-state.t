use v6;
use Test;

# The condition of an `elsif` or `orwith` clause runs in the block the whole
# conditional is in, so its `state` variables and flip-flops live as long as
# that block's.

plan 9;

sub run(&code) { my $out = ''; code({ $out ~= $_ }); $out }

is run(-> &p { for ^3 { if 0 { } elsif (state $n)++ { p "t$n" } else { p "e$n" } } }),
    'e1t2t3', 'state in an elsif condition';
is run(-> &p { for ^3 { if $_ == 9 { } elsif 0 { } elsif (state $n)++ { p "t$n" } else { p "e$n" } } }),
    'e1t2t3', 'in a later elsif, after conditions that run';
is run(-> &p { for ^3 { with Any { } elsif (state $n)++ { p "t$n" } else { p "e$n" } } }),
    'e1t2t3', 'in an elsif after a with';
is run(-> &p { for ^3 { with Any { } orwith (state $n)++ { p "t$n" } } }),
    't1t2t3', 'in an orwith';
is run(-> &p { for ^2 { for ^2 { if 0 { } elsif (state $n)++ { p "t$n" } else { p "e$n" } } } }),
    'e1t2e1t2', 'a new entry of the enclosing block starts over';
is run(-> &p { for <a 000 c d> { if 0 { } elsif /^'0'+$/ ff * { p "t$_" } else { p "e$_" } } }),
    'eat000tctd', 'a flip-flop in an elsif condition';
sub f { if 0 { 1 } elsif (state $n)++ { "t$n" } else { "e$n" } }
is (f, f, f).join, 'e1t2t3', 'as the value of a routine';
is (do for ^3 { if 0 { 1 } elsif (state $n)++ { "t$n" } else { "e$n" } }).join, 'e1t2t3',
    'as the value of a loop';
is run(-> &p { for ^3 { if 0 { } else { if (state $n)++ { p "t$n" } else { p "e$n" } } } }),
    'e1e1e1', 'an if inside a written else block is in a block of its own';
