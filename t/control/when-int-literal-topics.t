use Test;

# `when 2` on every kind of topic: an Int topic compares directly, every
# other topic keeps smartmatch's answer (numification, allomorphs, junctions,
# a `$_` parameter, a non-numeric topic's error).

plan 14;

sub classify($x) {
    given $x {
        when 0 { 'zero' }
        when 1 { 'one' }
        default { 'other' }
    }
}

is classify(0), 'zero', 'Int topic';
is classify(1), 'one', 'Int topic, second clause';
is classify(7), 'other', 'Int topic, default';
is classify(-0), 'zero', 'negative zero Int';
is classify(1.0), 'one', 'Rat topic numifies';
is classify(1e0), 'one', 'Num topic';
is classify('1'), 'one', 'Str topic numifies';
is classify(<1>), 'one', 'IntStr topic';
is classify(2**70 - 2**70 + 1), 'one', 'Int from big arithmetic';
is classify(2**70), 'other', 'BigInt topic';
my $r = do given 0|1 { when 1 { True }; default { False } };
ok $r, 'Junction topic';

sub topic-param($_) { when 3 { 'three' }; default { 'no' } }
is topic-param(3), 'three', 'a $_ parameter is the topic';

my $n = 0;
for ^300 -> $i {
    given $i % 3 {
        when 0 { $n += 1 }
        when 1 { $n += 2 }
        default { $n += 3 }
    }
}
is $n, 600, 'a when ladder in a hot loop';

is classify('abc'), 'other', 'a non-numeric Str topic does not match';
