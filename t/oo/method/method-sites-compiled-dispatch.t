use Test;

# Method calls the VM makes on its own (a `push` on a non-Array receiver, the
# text of a died-with object, a Hash/Bag subclass's delegation to its storage,
# a Range subclass's `Numeric`) run through the compiled method resolver
# (#20195), and give the same answers as rakudo.

plan 8;

my @s[2] = 1, 2;
throws-like { @s.push(3) }, X::IllegalOnFixedDimensionArray,
    'push on a shaped array is illegal';

class R is Range { }
is +R.new(1, 5), 5, 'a Range subclass numifies to its element count';

class E { method Str { 'custom-str' } }
try { die E.new };
is $!.message, 'custom-str', 'die with a plain object renders its own .Str';

try { die 'a', 'b' };
is $!.message, 'ab', 'a multi-argument die concatenates the .Str of each';

class H is Hash { }
my $h = H.new;
$h<a> = 1;
is $h.raku, '${:a(1)}', 'a Hash subclass renders through its storage';
is-deeply $h.keys.List, ('a',), 'and answers read-only methods from it';

class B is Bag { }
is B.new(<a a b>)<a>, 2, 'a Bag subclass reads AT-KEY from its storage';

class P {
    has @.items;
    method push($x) { @!items.push($x * 2); self }
}
my $p = P.new;
my $q = $p;
$q.push(3);
is-deeply $p.items, [6], 'a user push method is dispatched';
