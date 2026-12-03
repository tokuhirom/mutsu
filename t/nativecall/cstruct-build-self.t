use Test;
use NativeCall;

plan 11;

# A `repr('CStruct')` object owns its native body from the moment it is
# created, as rakudo's `CREATE` gives it one: `self` inside `BUILD`/`TWEAK`
# is already a CStruct, so a native call can take it (#20178, the
# Math::SparseMatrix::Native `BUILD` that calls `create_sparse_matrix(self,
# ...)`). Each expected value is rakudo 2026.11's.

sub memset(Pointer, int32, size_t --> Pointer) is native {*}

my ($build-repr, $tweak-repr);
class S is repr('CStruct') {
    has int32 $.a;
    has int32 $.b = 7;
    has int32 $.c;
    submethod BUILD(:$x = 0) {
        $build-repr = self.REPR;
        # C fills the whole body; BUILD then overwrites one field.
        memset(nativecast(Pointer, self), 1, 12);
        $!a = $x;
    }
    submethod TWEAK { $tweak-repr = self.REPR }
}

my $s = S.new(:x(3));
is $build-repr, 'CStruct', 'self inside BUILD is a CStruct';
is $tweak-repr, 'CStruct', 'self inside TWEAK is a CStruct';
is $s.REPR, 'CStruct', 'the built object is a CStruct';
is $s.a, 3, 'a field BUILD assigned after the native call';
is $s.c, 0x01010101, 'a field the native call wrote in BUILD';
is $s.b, 0x01010101,
    'an initializer does not overwrite a field the native call filled';
is nativecast(CArray[int32], $s)[0, 1, 2], (3, 0x01010101, 0x01010101),
    'and every field is in the native body';

class T is repr('CStruct') {
    has int32 $.a;
    has int32 $.b = 7;
    submethod BUILD(:$x = 0) { $!a = $x }
}
is nativecast(CArray[int32], T.new(:x(3)))[0, 1], (3, 7),
    'an initializer BUILD left alone runs after it, into the body';

class P is repr('CStruct') {
    has int32 $.a = 4;
    has int32 $.b;
}
my $p = P.new(:b(5));
is nativecast(CArray[int32], $p)[0, 1], (4, 5),
    'an initializer and a named argument land in the body without a BUILD';

class Q is repr('CStruct') {
    has int32 $.a;
    method new(:$a) { self.bless(:$a) }
    submethod TWEAK { memset(nativecast(Pointer, self), 2, 4) }
}
is Q.new(:a(9)).a, 0x02020202, 'a bless-built object is a CStruct in TWEAK';

# A method reading `$!field` re-reads it from C on every call, also once the
# call has been cached: C wrote the field after the object was built.
class R is repr('CStruct') {
    has int32 $.n;
    method get() { $!n }
}
sub filled($v) { my $r = R.new; memset(nativecast(Pointer, $r), $v, 4); $r }
my @got;
@got.push: filled($_).get for 1..3;
is @got, (0x01010101, 0x02020202, 0x03030303),
    'a $!field read sees what C wrote, call after call';
