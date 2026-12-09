use Test;

# A list's .hash / .Hash builds the hash through the rows on every call
# route; a type-object key stringifies to "" with Rakudo's "uninitialized
# value" warning, or through a user Str.

is-deeply (a => 1, b => 2).hash, {a => 1, b => 2}, 'pairs .hash';
is-deeply (1, 2, 3, 4).Hash, {'1' => 2, '3' => 4}, 'flat .Hash';
my @a = <x 1 y 2>;
is @a.hash<y>, 2, '.hash of an array variable';
is @a.Hash.^name, 'Hash', '.Hash of an array variable';

my $warnings = 0;
{
    CONTROL { when CX::Warn { $warnings++; .resume } }
    is (Int, 1).hash{''}, 1, 'a type-object key is the empty string (.hash)';
    is (Int, 1).Hash{''}, 1, 'a type-object key is the empty string (.Hash)';
    my @t = Int, 1;
    is @t.hash{''}, 1, 'a type-object key from an array variable';
    my $m = 'hash';
    is (Int, 1)."$m"(){''}, 1, 'dynamic .hash';
}
is $warnings, 4, 'each type-object key warns';

class K { method Str { 'kk' } }
is (K, 1).hash<kk>, 1, 'a type-object key with a user Str';

done-testing;
