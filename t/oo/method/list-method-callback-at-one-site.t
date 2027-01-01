use Test;

plan 25;

# `.sort(&by)` and `.first(&matcher)` run again and again at one call site,
# which remembers how the call is answered: each sub is called with several
# receivers in turn.

sub by-int(\list) { list.sort(*.Int) }
sub above(\list, $n) { list.first({ $_ > $n }) }

my @one = '7',;
my @three = <10 9 8>;
my Int @typed = 3, 1, 2;
my int @native = 3, 1, 2;
my $item = [3, 1, 2];
for ^3 { by-int(@one); above(@one, 1) }
is by-int(@one).List, ('7',), 'one element';
is by-int(@three).List, <8 9 10>, 'three strings by number';
is by-int(@typed).List, (1, 2, 3), 'a typed array';
is by-int(@native).List, (1, 2, 3), 'a native array';
is by-int($item).List, (1, 2, 3), 'an array in a scalar';
is by-int((3, 1, 2)).List, (1, 2, 3), 'a list';
is by-int([]).List, (), 'nothing';
is by-int(1 .. 3).List, (1, 2, 3), 'a range';
is-deeply @three, [<10 9 8>], 'the array itself stays as it was';
isa-ok by-int(@one), Seq, 'the answer is a Seq';

my %h = a => 1;
my @found;
@found.push(%h.keys.first({ $_ eq 'a' })) for ^3;
is @found, <a a a>, '.keys.first';
@found = ();
@found.push(%h.values.sort(*.Int).first(* > 0)) for ^3;
is @found, (1, 1, 1), '.values.sort.first';

# A Seq somebody else holds is used up by the call.
sub spent($kept) { $kept.first({ $_ > 1 }) }
my @spent;
for ^3 {
    my $kept = (1, 2, 3).Seq;
    my $got = spent($kept);
    @spent.push($got);
    @spent.push((try $kept.List.elems) // $!.^name);
}
is @spent, (2, 'X::Seq::Consumed') xx 3, 'a held Seq is consumed';
my $cached = (1, 2, 3).Seq;
$cached.cache;
is (^3).map({ spent($cached) }), (2, 2, 2), 'a cached one is not';

# Values, not the array's elements.
my @src = 3, 1, 2;
for ^2 { try { $_ = 9 for @src.sort(*.Int) } }
is-deeply @src, [3, 1, 2], 'sort with a comparator hands out values';

# Elements that are Seqs nothing has read.
my $ran = 0;
for ^2 {
    my @lists = (3, 1).map({ $ran++; $_ }), (2,).map({ $ran++; $_ });
    is @lists.sort(*.elems).map(*.elems), (1, 2), 'unread Seqs as elements';
}

# Ways out of the callback.
sub leaves(@a) { @a.first({ return 'left' if $_ == 2; False }); 'stayed' }
is (leaves([1, 2]), leaves([1, 3]), leaves([1, 2])), <left stayed left>, 'return';
sub dies-in(@a) { try @a.sort({ die "no $_" }); $!.message }
is (dies-in([5]), dies-in([5])).unique.elems, 1, 'die';

{
    my class Own is Array { method sort(|) { 'own sort' }; method first(|) { 'own first' } }
    my $own = Own.new(3, 1);
    is by-int($own), 'own sort', 'a subclass with a sort of its own';
    is above($own, 1), 'own first', '... and a first';
    is by-int(@one).List, ('7',), 'a plain array after it';
}

{
    my $wrapped = Any.^lookup('first').wrap(method (|c) { 'wrapped' });
    is %h.keys.first({ True }), 'wrapped', 'a wrapped first on a Seq';
    Any.^lookup('first').unwrap($wrapped);
    is %h.keys.first({ True }), 'a', '... unwrapped';
}

is (^3).map({ %h.keys.first({ last }) // 'none' }), <a a a>, 'last in the matcher';
