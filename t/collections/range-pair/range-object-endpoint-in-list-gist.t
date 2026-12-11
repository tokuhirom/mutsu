use Test;

# A Range element whose endpoint is a user object gists that endpoint through
# its `.raku` inside a list, array, hash or pair, as the Range alone does
# (#20941), whether rendered by `.gist`, `say` or `note`.

plan 8;

class EC does Real { has $.n; method Bridge() { $.n.Bridge } }
my $l = EC.new(n => 2);

my @a = 9, ^$l;
is @a.gist, '[9 0..^EC.new(n => 2)]', 'an Array element';
is (9, 0..$l).gist, '(9 0..EC.new(n => 2))', 'a List element';
is [0..$l,].gist, '[0..EC.new(n => 2)]', 'an itemized Array literal';
is (a => 0..$l).gist, 'a => 0..EC.new(n => 2)', 'a Pair value';
is %(k => 0..$l).gist, '{k => 0..EC.new(n => 2)}', 'a Hash value';

# `say` renders through its own probe.
my $out = '';
{
    my $*OUT = class { method print(*@s) { $out ~= @s.join }; method flush {} }.new;
    say @a;
}
is $out, "[9 0..^EC.new(n => 2)]\n", 'say of the Array';

# Ranges of plain endpoints keep their pure rendering.
is [1..3, "a".."c", 1.5..3].gist, '[1..3 "a".."c" 1.5..3]', 'plain Range elements';
is (0..5,).gist, '(0..5)', 'an Int Range element';
