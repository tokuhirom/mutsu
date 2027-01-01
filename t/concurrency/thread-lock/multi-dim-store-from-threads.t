use Test;
use lib $?FILE.IO.parent(3).add('lib-file-scalars');
use MultiDimStores;

# A store through a multi-dimensional subscript took the container out of its
# variable while it ran: a store of another thread found none there, and the
# whole array was lost.

plan 43;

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

together &store-star;
is stored[0][^3].join(' '), '1 2 3', 'with a subscript that is code';

my @c = [1, 2, 3, [0, 0]],;
together { @c[*-1][3; *-1] = $_ };
is @c[0].elems, 4, 'below a subscript that is code';
my @l = 1, 2, 3, [0, 0];
together { @l[3; (0, *-1)] = $_, $_ };
is @l[3].elems, 2, 'a list with code in it';
@c[*-1][*-1; *-1] = 'last';
is @c[0][3][1], 'last', 'the element that the code names';
@l[3; (*-2, *-1)] = 5, 6;
is-deeply @l[3], [5, 6], 'the elements that a list of code names';
is (@l[3; *-1] = 7).raku, '(7,)', 'what the store answers';

# Slices by a range, and the other ways to write a plain subscript.
enum Place <first second>;
sub rows { [[0, 0, 0] xx 4] }

my @range = 1, 2, 3;
together { @range[3; 0..3] = 1, 2, 3, 4 };
is-deeply @range, [1, 2, 3, [1, 2, 3, 4]], 'a range';
my @upto = 1, 2, 3;
together { @upto[3; ^4] = 1, 2, 3, 4 };
is-deeply @upto, [1, 2, 3, [1, 2, 3, 4]], 'an open range';
my @outer = [], [];
together { @outer[0..1; $_] = 1, 2 };
is-deeply @outer, [[1, 1, 1, 1], [2, 2, 2, 2]], 'a range that is not the last subscript';
my @seq;
together { @seq[1; (0, 1).Seq] = 1, 2 };
is-deeply @seq[1], [1, 2], 'a Seq';
my %strings;
together { %strings{'a'..'c'; $_} = 1, 2, 3 };
is-deeply %strings<b>.keys.sort.List, <0 1 2 3>.map(*.Str).List, 'a range of strings';

my $rat = rows;
together { $rat[$_; 1.5] = 1 };
is-deeply $rat.map(*[1]).List, (1, 1, 1, 1), 'a Rat';
my $enum = rows;
together { $enum[$_; second] = 1 };
is-deeply $enum.map(*[1]).List, (1, 1, 1, 1), 'an enum value';
my $allomorph = rows;
together { $allomorph[$_; <2>] = 1 };
is-deeply $allomorph.map(*[2]).List, (1, 1, 1, 1), 'an IntStr';

my Array @typed;
together { @typed[3; $_] = 1 };
is-deeply @typed[3], [1, 1, 1, 1], 'elements of type Array';

class Holder { has @.cells = 1, 2; method store { @!cells[3; 0..1] = 1, 2 } }
my $holder = Holder.new;
together { $holder.store };
is-deeply $holder.cells[3], [1, 2], 'an attribute';
