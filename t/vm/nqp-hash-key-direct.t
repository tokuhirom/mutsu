use Test;
use nqp;

plan 13;

# `nqp::atkey` / `existskey` / `bindkey` on a hash storage with a `Str` key
# take a direct path (ADR-9291 N4); every other operand shape keeps the op
# table's. Both must answer the same.

my $h := nqp::hash();
is nqp::bindkey($h, 'a', 1), 1, 'bindkey answers the bound value';
nqp::bindkey($h, 'a', 2);
is nqp::atkey($h, 'a'), 2, 'bindkey of a present key replaces its value';
is nqp::existskey($h, 'a'), 1, 'existskey of a present key';
is nqp::existskey($h, 'b'), 0, 'existskey of an absent key';
ok nqp::isnull(nqp::atkey($h, 'b')), 'atkey of an absent key is null';

# A non-Str key is stringified by the op table.
nqp::bindkey($h, 42, 'x');
is nqp::atkey($h, '42'), 'x', 'an Int key binds under its text';
is nqp::atkey($h, 42), 'x', 'an Int key reads under its text';

# A key in a container.
my $k = 'a';
is nqp::atkey($h, $k), 2, 'a key held in a variable';

# A Raku Hash's storage: atkey answers the entry's container, so a bind
# through it shows in the Hash.
my %rh = x => 1;
my $storage := nqp::getattr(%rh, Map, '$!storage');
is nqp::existskey($storage, 'x'), 1, 'existskey on a Hash storage';
nqp::atkey($storage, 'x') = 5;
is %rh<x>, 5, 'atkey on a Hash storage answers the shared container';
nqp::bindkey($storage, 'y', 9);
is %rh<y>, 9, 'bindkey on a Hash storage shows in the Hash';

# In a loop, as module code calls them.
sub count(int $n) {
    my int $i = 0;
    my $c := nqp::hash();
    my int $hits = 0;
    while $i < $n {
        nqp::bindkey($c, 'k', nqp::add_i($i, 0));
        $hits = $hits + 1 if nqp::existskey($c, 'k');
        $i = $i + 1;
    }
    "$hits {nqp::atkey($c, 'k')}"
}
is count(500), '500 499', 'the ops in a loop';

# A target that is no hash.
class K { }
dies-ok { nqp::bindkey(K.new, 'q', 1) }, 'bindkey on an object that is no hash dies';
