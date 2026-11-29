use Test;
use NativeCall;

# An explicitly-managed string's buffer belongs to the C library from then on:
# "all memory management for explicitly managed strings must be handled by the
# C library itself" (Language/nativecall.rakudoc). So C may `free()` it, which
# is only valid if the buffer came from the C library's own `malloc`, so mutsu
# allocates these buffers with `libc::malloc`. A buffer from Rust's global
# allocator works only while that allocator is `System`; with jemalloc
# installed (#19198) glibc aborted this file with "munmap_chunk(): invalid
# pointer".
#
# Verified against Rakudo (MoarVM allocates them with the C `malloc` too).

plan 4;

sub free(Str) is native('c', v6) { * }
sub strlen(Str --> size_t) is native('c', v6) { * }
sub malloc(size_t --> Pointer) is native('c', v6) { * }

my $managed = explicitly-manage('owned by C now');
is strlen($managed), 14, 'C reads the managed buffer';
lives-ok { free($managed) }, 'and may free it with its own free()';

# Many of them, so a heap the frees had corrupted would be noticed by the
# allocations that follow.
lives-ok {
    for ^200 -> $i {
        my $s = explicitly-manage('managed string number ' ~ $i);
        free($s) if $i %% 2;
    }
}, 'freeing many managed buffers leaves the C heap consistent';
ok malloc(64).defined, 'the C allocator still works afterwards';
