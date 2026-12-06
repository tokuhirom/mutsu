use Test;

plan 2;

# Regression reduced from Acme::Skynet's t/chainlabel.t.
my %paths;
%paths.push('.' => 'stab');
%paths.push('.' => 'pleas');
for %paths{'.'}.values -> $value { }
%paths.push('.' => 'ARG:0');
is-deeply %paths{'.'}, ['stab', 'pleas', 'ARG:0'],
    'a shared Hash.push stack stays flat when another value is pushed';

my %more;
%more.push('key' => [1, 2]);
for %more<key>.values -> $value { }
%more.push('key' => [3]);
is-deeply %more<key>, [1, 2, [3]],
    'a shared stack keeps pushed arrays as elements';

done-testing;
