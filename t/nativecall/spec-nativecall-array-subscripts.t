# A file that imports NativeCall has its `[ ]` candidates, which take a `CArray`,
# at every subscript. Arrays, CArrays and objects with an `AT-POS` go through the
# same subs here, often enough to run as compiled bodies. The answers are rakudo's.
use NativeCall;
use Test;

class Own does Positional {
    has @.d;
    method AT-POS($i) { @!d[$i] * 100 }
    method elems { @!d.elems }
}
class Holder {
    has @.a;
    method at($i) { @!a[$i] }
    method last { @!a[*-1] }
    method store($i, $v) { @!a[$i] = $v; @!a[$i] }
}
sub rd($a, $i) { $a[$i] }
sub rda(@a, $i) { @a[$i] }
sub wr($a, $i, $v) { $a[$i] = $v; $a[$i] }
sub nest(@m, $i, $j) { @m[$i][$j] }
sub copy-to(@items, Mu $type) { my $array = CArray[$type].new; $array[$_] = @items[$_] for ^@items.elems; $array }
sub copy-decl(@items, Mu $type --> CArray) { my $array = CArray[$type].new; $array[$_] = @items[$_] for ^@items.elems; $array }

my @plain = 1, 2, 3;
my Int @typed = 4, 5, 6;
my int @nat = 7, 8, 9;
my $c = CArray[int32].new(10, 11, 12);
my $n = CArray[num64].new(1.5e0, 2.5e0);
my $own = Own.new(d => [1, 2, 3]);
my $holder = Holder.new(a => [1, 2, 3]);

my @cases =
    'an Array'                  => { rd(@plain, 1) }, 2,
    'a typed Array'             => { rd(@typed, 1) }, 5,
    'a native array'            => { rd(@nat, 1) }, 8,
    'a CArray'                  => { rd($c, 1) }, 11,
    'an object with AT-POS'     => { rd($own, 1) }, 200,
    'a List'                    => { rd((1, 2, 3), 1) }, 2,
    'an Array as @a'            => { rda(@plain, 2) }, 3,
    'a typed Array as @a'       => { rda(@typed, 2) }, 6,
    'a native array as @a'      => { rda(@nat, 2) }, 9,
    'a List as @a'              => { rda((5, 6, 7), 2) }, 7,
    'an object as @a'           => { rda($own, 2) }, 300,
    'past the end'              => { rda(@plain, 7).defined }, False,
    'a row'                     => { nest([[1, 2], [3, 4]], 1, 0) }, 3,
    'a CArray as a row'         => { nest([$n, $n], 1, 0) }, 1.5e0,
    'a store into a CArray'     => { wr(CArray[int32].new(1, 2), 1, 7) }, 7,
    'a store into an Array'     => { wr([1, 2], 1, 7) }, 7,
    'from the end'              => { @plain[*-1] }, 3,
    'a slice of a CArray'       => { $c[0 .. 1].join(',') }, '10,11',
    'an upto slice'             => { $c[^2].join(',') }, '10,11',
    'a slice of an Array'       => { @plain[0, 2].join(',') }, '1,3',
    'an attribute'              => { $holder.at(1) }, 2,
    'an attribute from the end' => { $holder.last }, 3,
    'an attribute store'        => { $holder.store(0, 1) }, 1,
    'both in a map block'       => { @plain.map({ $c[0] + @plain[1] + $_ }).join(',') }, '13,14,15',
    'a pointy block'            => { (1, 2).map(-> $x { @plain[$x] }).join(',') }, '2,3',
    'a copy into num64'         => { my $a = copy-to([1e0, 2e0], num64); "$a[0] $a[1] $a.elems()" }, '1 2 2',
    'a copy into int16'         => { my $a = copy-to([1, 2, 3], int16); "$a[0] $a[2] $a.elems()" }, '1 3 3',
    'a copy with a return type' => { my $a = copy-decl([1, 2], int32); "$a[1] {$a ~~ CArray[int32]} {$a ~~ CArray[num64]}" }, '2 True False',
    'the type in a variable'    => { my $t = int16; CArray[$t].new(3, 4)[1] }, 4;

plan @cases / 2 + 3;
for @cases -> $case, $want {
    my &run = $case.value;
    my $bad;
    for ^400 { my $got = run(); $bad //= "call $_: {$got.raku}" unless $got eqv $want || $got == $want }
    is $bad, Any, $case.key;
}

# A candidate of the file's own beside NativeCall's.
{
    multi sub postcircumfix:<[ ]>(@a, Str:D $i) { "str$i" }
    sub own(@a, $i) { @a[$i] }
    my $got;
    $got = own(@plain, 'k') ~ own(@plain, 1) for ^400;
    is $got, 'strk2', 'a candidate for an Array is still asked';
}

# Types that are no native type, and a sub of a class's name.
{
    sub make($t) { CArray[$t].new }
    make(int32) for ^400;
    dies-ok { make(Cool) }, 'CArray of a type that is not native dies after many calls';
    is make(num64).^name, CArray[num64].^name, 'and another native type still works';
}
