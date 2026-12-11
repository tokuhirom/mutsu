use Test;

# The Str of a Range whose endpoint is a user object doing Real is its
# elements joined by spaces, in every string context (#20942).

plan 14;

class EC does Real { has $.n; method Bridge() { $.n.Bridge } }
my $l = EC.new(n => 2);

is (0..$l).Str, '0 1 2', '.Str';
is ~(0..$l), '0 1 2', 'prefix ~';
is "{0..$l}", '0 1 2', 'interpolation';
is (0..$l) ~ 'x', '0 1 2x', 'infix ~';
ok (0..$l) eq '0 1 2', 'eq';
is ($l..4).Str, '2 3 4', 'object start endpoint';
is ~(0..^$l), '0 1', 'excluded end';
is (0..$l).Str.WHAT, Str, '.Str is a Str';
is join(',', 0..$l), '0,1,2', 'join sub over the range';
is join(',', 0..$l, 5), '0,1,2,5', 'join sub flattening the range';
is join(',', $l), '2', 'join sub over the object itself';
is (0..$l).join(','), '0,1,2', '.join';

my $out = '';
{
    my $*OUT = class { method print(*@a) { $out ~= @a.join } };
    put 0..$l;
    print $l..3;
}
is $out, "0 1 2\n2 3", 'put and print';
is (0..$l).gist, '0..EC.new(n => 2)', '.gist still renders the endpoints';
