use Test;
use NativeCall;

# `&cb (Pointer, Pointer --> int32)` describes the callback of an `is native`
# routine. The callback is not taken apart by it, in a method as in a sub.
plan 4;

my sub ascending(Pointer $x, Pointer $y --> int32) {
    nativecast(CArray[int32], $x)[0] <=> nativecast(CArray[int32], $y)[0]
}

sub sort-ints(CArray[int32], size_t, size_t, &cmp (Pointer, Pointer --> int32))
    is native is symbol('qsort') { * }
my $a = CArray[int32].new(3, 1, 2);
sort-ints($a, 3, 4, &ascending);
is $a.list, (1, 2, 3), 'a native sub calls it';

class Ints is repr('CPointer') {
    method sort(size_t, size_t, &cmp (Pointer, Pointer --> int32))
        is native is symbol('qsort') { * }
}
$a = CArray[int32].new(3, 1, 2);
nativecast(Ints, $a).sort(3, 4, &ascending);
is $a.list, (1, 2, 3), 'a native method calls it';

class Plain { method m(&c (Int)) { 1 } }
throws-like { Plain.new.m(sub (Int $x) { }) }, X::Cannot::Capture,
    'an ordinary method takes its argument apart';

# `bsearch` hands its key on as it is, here NULL.
sub bsearch(Pointer, CArray[int32], size_t, size_t, &cmp (Str, Pointer --> int32) --> Pointer)
    is native { * }
my $key;
bsearch(Pointer, $a, 3, 4, sub (Str $k, Pointer $e --> int32) { $key = $k.raku; 0 });
is $key, 'Str', 'a NULL string is the type object in the callback';
