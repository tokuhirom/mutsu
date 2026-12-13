use v6;
use Test;
use NativeCall;

# `cglobal('libc.so.6', 'errno', int32)` shows the errno that the program's
# own native calls left, never one set by the runtime's internal I/O (a precomp
# cache `mkdir` finding its directory, a module search `stat` missing a file).
# mutsu showed EEXIST at startup, which failed IConv's t/02-conversion.t
# ("errno is 0" after a successful conversion). Identical under raku.

plan 5;

if $*KERNEL.name ne 'linux' {
    skip 'reads glibc errno', 5;
    exit;
}

my $errno := cglobal('libc.so.6', 'errno', int32);
sub open(Str, int32 --> int32) is native { * }
sub close(int32 --> int32) is native { * }

is $errno, 0, 'errno starts at 0 although module loading did I/O';

is open('/nonexistent-mutsu-errno-test', 0), -1, 'a failing native open returns -1';
is $errno, 2, 'errno is ENOENT after the failing native call';

is close(-1), -1, 'a failing native close returns -1';
is $errno, 9, 'errno is EBADF after the next failing native call';
