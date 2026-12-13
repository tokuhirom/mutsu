use Test;
use NativeCall;

# A C free() of a CStruct body mutsu allocated is absorbed: the object keeps
# its body until it dies, instead of handing libc a block it never allocated
# (ADR-21683, #21683, NativeHelpers::iovec).

plan 4;

class S is repr('CStruct') {
    has int32 $.a;
    has int64 $.b;
}

sub free(Pointer) is native { * }
sub malloc(size_t --> Pointer) is native { * }

lives-ok { free(nativecast(Pointer[void], S.new(a => 7, b => 42))) },
    'free() of a Pointer[void] cast of an owned body';
lives-ok { free(nativecast(Pointer, S.new(a => 1, b => 2))) },
    'free() of a plain Pointer cast of an owned body';

my $p = malloc(16);
ok $p.defined, 'malloc gives a pointer';
lives-ok { free($p) }, 'free() of malloc memory still reaches libc';
