# ADR-21203 amendment A2.2: `sub`s in a cache-served unit's class body
# (t/modules/compunit/deferred-class-body-sub-precomp.t).
use NativeCall;
unit class DeferredClassSub::Native;
my $counter = 10;
my constant K = 3;
constant LIBC = 'libc.so.6';
sub libc { 'libc.so.6' }
my $early = early-fn();
sub early-fn { 'early' }
sub labs(long --> long) is native(LIBC) { * }
sub atoi(Str --> int32) is native(&libc) { * }
sub plain($x) { $x + K }
sub counter { $counter++ }
sub exported is export { 'exp' }
our sub ours { 'ours' }
method a { labs(-5) ~ ' ' ~ atoi('42') ~ ' ' ~ plain(1) }
method b { counter() ~ ' ' ~ counter() ~ ' ' ~ $early }
method c {
    (&plain.name, DeferredClassSub::Native::<&plain>.defined, ::('&plain')(2), EVAL('plain(3)'))
}
