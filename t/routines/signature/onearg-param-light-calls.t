use Test;

# `+@r` binds the elements of a lone iterable argument, else the arguments as
# they are: a sub, a block and a routine called from MAIN-like nested code.

plan 51;

sub k(+@r) { @r.raku }
my @a = 1, 2;
my $item = [4, 5];
my %h = l => [1, 2];
my Int @typed = 1, 2;

is k(), '[]', 'no argument';
is k(1), '[1]', 'one number';
is k('a', 'b'), '["a", "b"]', 'two strings';
is k(@a), '[1, 2]', 'an array gives its elements';
is k((1, 2)), '[1, 2]', 'so does a list';
is k($item), '[[4, 5],]', 'an itemized array is one element';
is k($(1, 2)), '[(1, 2),]', 'and an itemized list';
is k(@a, 3), '[[1, 2], 3]', 'an array beside another argument stays whole';
is k((1, 2), (3, 4)), '[(1, 2), (3, 4)]', 'two lists';
is k([1, [2, 3]]), '[1, [2, 3]]', 'only the outer array is taken apart';
is k(|@a), '[1, 2]', 'a slip';
is k([]), '[]', 'an empty array';
is k(1..3), '[1, 2, 3]', 'a range';
is k(%h<l>), '[[1, 2],]', 'an element of a hash';
is k(@(%h<l>)), '[1, 2]', 'its list';
is k(@typed), '[1, 2]', 'a typed array';
is k(Int), '[Int]', 'a type object';
is k(Nil), '[Any]', 'Nil';
is k(1, Nil), '[1, Any]', 'Nil beside a number';
is k((Nil,)), '[Any]', 'Nil in a list';
sub keeps(**@r) { @r.raku }
is keeps(Nil, (1, 2)), '[Any, (1, 2)]', '**@r stores it the same way';
is k((a => 1)), '[:a(1)]', 'a pair in parentheses';
is k((1, 2).Seq), '(1, 2)', 'a Seq';
dies-ok { k(1, :foo) }, 'no named argument is taken';
dies-ok { k(@a, :foo) }, 'nor beside an array';

class Many does Iterable { method iterator { (1, 2, 3).iterator } }
is k(Many.new).contains('Many'), True, 'an iterable object is one element';
class Own is Array { }
is k(Own.new(1, 2)), '[1, 2]', 'a subclass of Array';

my $proxied := Proxy.new(FETCH => { 42 }, STORE => -> $, $v { });
is k($proxied), '[42]', 'a Proxy';
my @held;
@held[0] := $proxied;
is k(@held), '[42]', 'an array that holds one';

# The array is the routine's own.
sub stores(+@r) { @r[0] = 9; @r.push(5); @r.raku }
is stores(@a), '[9, 2, 5]', 'stores and pushes';
is stores(1), '[9, 5]', 'into one made of a scalar';
is @a.raku, '[1, 2]', "the caller's array is untouched";
my $n = 7;
sub first-is(+@r) { @r[0] = 0; $n }
is first-is($n), 7, 'and so is a variable';

sub after($x, +@r) { "$x:" ~ @r.raku }
is after(1), '1:[]', 'after a positional: nothing left';
is after(1, @a), '1:[1, 2]', 'one array left';
is after(1, 2, 3), '1:[2, 3]', 'two arguments left';

sub with-hash(+@r, *%o) { @r.raku ~ %o.raku }
is with-hash(@a), '[1, 2]{}', 'with *%o, no named argument';
is with-hash(@a, :z(3)), '[1, 2]{:z(3)}', 'with one';
sub with-named(+@r, :$z) { @r.raku ~ ($z // 'none') }
is with-named(@a), '[1, 2]none', 'with :$z, not passed';
is with-named(1, :z(3)), '[1]3', 'passed';

multi many(+@r) { 'many ' ~ @r.elems }
multi many(Int $a) { 'one' }
is (many(1), many(@a), many(1, 2)), ('one', 'many 2', 'many 2'), 'a multi';

# A block, and the calls of a loop, whose site is warm after the first.
my &f = -> +@r { @r.raku };
is f(1) ~ f(@a) ~ f(1, 2) ~ f($item), '[1][1, 2][1, 2][[4, 5],]', 'a block';
is (1, 2, 3).map(-> +@r { @r.raku }).join('|'), '[1]|[2]|[3]', '.map over numbers';
is ((1, 2), (3, 4)).map(-> +@r { @r.raku }).join('|'), '[1, 2]|[3, 4]', '.map over lists';
is ([1, 2], $item, 3, @a).map({ k($_) }).join('|'), '[1, 2]|[[4, 5],]|[3]|[1, 2]',
    'one site, arguments of each kind';

sub nested($m) { my $s = ''; for ^$m { $s ~= k($_) ~ k(@a) }; $s }
is nested(2), '[0][1, 2][1][1, 2]', 'called in a loop of another sub';
sub recurse($d, +@r) { $d ?? recurse($d - 1, @r) !! @r.raku }
is recurse(3, @a), '[1, 2]', 'handed on';
is recurse(3, 1, 2), '[1, 2]', 'from two arguments';
is (-> $x, +@r { $x + @r.elems })(1, 2, 3), 3, 'a block with a positional';

# A block held in a variable of the program, called from a sub.
my &flat = -> *@r { @r.raku };
sub from-a-sub($m) { my @s; for ^$m { @s.push: f($_) ~ flat($_, @a) ~ f(@a) }; @s.join('|') }
is from-a-sub(3), '[0][0, 1, 2][1, 2]|[1][1, 1, 2][1, 2]|[2][2, 1, 2][1, 2]', 'a block held in a variable';
my &writes = -> +@r { @r[0] = 9; @r.raku };
sub writes-from-a-sub { (writes(@a) ~ writes(3)) xx 2 }
is writes-from-a-sub() ~ @a.raku, '[9, 2][9] [9, 2][9][1, 2]', 'one that writes its array';
