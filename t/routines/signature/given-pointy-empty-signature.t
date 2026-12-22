use Test;

# #22971: `given EXPR -> { }` calls a block that takes no parameters with the
# topic, which dies as on rakudo.

plan 4;

throws-like { given 1 -> { 2 } }, Exception,
    message => /'Too many positionals passed; expected 0 arguments but got 1'/,
    'an empty pointy signature refuses the topic';

my $r = do given 3 { $_ * 2 };
is $r, 6, 'a block without a signature takes the topic';

my @seen;
given 1 -> $x, $y? { @seen.push: $x, $y }
is-deeply @seen, [1, Mu], 'a signature with an optional parameter';

given 5 -> $v { is $v, 5, 'a single parameter binds the topic' }
