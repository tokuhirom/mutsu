use Test;
use lib $?FILE.IO.parent(3).add('lib-file-scalars');
use MultiDimStores;

# A store through a multi-dimensional subscript took the container out of its
# variable while it ran: a store of another thread found none there, and the
# whole array was lost.

plan 16;

sub together(&store) {
    my @failed = (await (^4).map: -> $t { start { my $failed = ''; for ^60 { store($t); CATCH { default { $failed = .message } } }; $failed } }).grep(*.chars);
    is @failed.join('|'), '', 'no store fails';
}

my @a = 1, 2, 3;
together { @a[3; $_] = $_ };
is-deeply @a, [1, 2, 3, [0, 1, 2, 3]], 'an array of the program';

my %h = k => 1;
together { %h{"r"; "c$_"} = $_ };
is-deeply %h, %(k => 1, r => %(c0 => 0, c1 => 1, c2 => 2, c3 => 3)), 'a hash of the program';

my @n = [[], [], [], []],;
together { @n[0][$_; 1] = $_ };
is-deeply @n[0].map(*[1]).List, (0, 1, 2, 3), 'below another subscript';

my @s[4; 2];
together { @s[$_; 1] = $_ };
is-deeply (^4).map({ @s[$_; 1] }).List, (0, 1, 2, 3), 'a shaped array';

together &store-my;
together &store-our;
together &store-hash;
my ($my, $our, $hash) = stored;
is-deeply $my.Array, [1, 2, 3, [0, 1, 2, 3]], 'a my array of a module';
is-deeply $our.Array, [1, 2, 3, [0, 1, 2, 3]], 'an our array of a module';
is-deeply $hash.Hash, %(k => 1, r => %(c0 => 0, c1 => 1, c2 => 2, c3 => 3)), 'a hash of a module';

# A subscript that is code runs without the lock; the array is there all the same.
together &store-star;
is stored[0][^3].join(' '), '1 2 3', 'with a subscript that is code';
