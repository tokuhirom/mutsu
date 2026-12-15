use Test;
use NativeCall;

plan 5;

# A NativeCall callback parameter declared as a CStruct class is the struct
# at the address C passed, and `$!field = v` on such a cast struct writes C
# memory. An `our method` taken as `&Class::name` runs as the callback.
# (Cairo's `write_to_png_stream(&StreamClosure::write, $closure)`.)

my class Cell is repr('CStruct') {
    has int32 $.v;
    our method cmp(Cell $other --> int32) { $!v <=> $other.v }
}

sub qsort(Pointer, size_t, size_t, &cmp (Cell, Cell --> int32)) is native { * }

my @a := CArray[int32].new(5, 3, 9, 1);
qsort(nativecast(Pointer, @a), 4, 4, &Cell::cmp);
is-deeply @a.list, (1, 3, 5, 9).Seq.list, 'an our method sorts as a callback taking CStruct arguments';

my @seen;
sub by-value(Cell $x, Cell $y --> int32) { @seen.push($x.^name); $x.v <=> $y.v }
qsort(nativecast(Pointer, @a), 4, 4, &by-value);
is @seen[0], 'Cell', 'a CStruct callback parameter arrives as the struct class';

my class Counter is repr('CStruct') {
    has size_t $.n;
    method bump(size_t $by) { $!n += $by }
    our method add(size_t $by) { $!n += $by; 0 }
}
my $c = Counter.new(:n(10));
my $h = nativecast(Counter, nativecast(Pointer, $c));
$h.bump(1);
is $c.n, 11, '$!field += v in a method of a cast struct writes C memory';
&Counter::add($h, 2);
is $c.n, 13, 'an our method called as a routine on a cast struct writes C memory';
is $h.n, 13, 'the cast struct reads the same memory';
