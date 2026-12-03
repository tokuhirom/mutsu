use Test;

plan 12;

# `.WHICH` of a typed Array or Hash leads with its parameterized type, its
# `.^name`, as on rakudo (#20161). Each answer below is rakudo 2026.11's; the
# numeric id is masked.

sub which-type($v) { $v.WHICH.Str.subst(/\d+$/, 'N') }

my Int @e = 1, 2;
is which-type(@e), 'Array[Int]|N', 'a typed array';
my Int @t = 1..*;
is which-type(@t), 'Array[Int]|N', 'a lazy typed array';
my Int @si[2];
is which-type(@si), 'Array[Int]|N', 'a shaped typed array';
my int @n = 1, 2;
is which-type(@n), 'array[int]|N', 'a native array';
is which-type(Array[Str].new), 'Array[Str]|N', 'an Array[Str] object';
my Int %g;
is which-type(%g), 'Hash[Int]|N', 'a typed hash';
my %h{Int};
is which-type(%h), 'Hash[Any,Int]|N', 'an object hash';
my Str %o{Int};
is which-type(%o), 'Hash[Str,Int]|N', 'a typed object hash';

my @p = 1, 2;
is which-type(@p), 'Array|N', 'an untyped array';
my %q = a => 1;
is which-type(%q), 'Hash|N', 'an untyped hash';
is which-type((1, 2)), 'List|N', 'a list';

my $w = @e.WHICH;
ok $w eq @e.WHICH, 'the identity is stable across reads';
