use Test;
use NativeCall;

plan 2;

# A handle cast from a Raku-allocated CStruct views the struct's own body, so
# it keeps the struct alive: the Gnome modules keep only
# `nativecast(N-GObject, $n-rgba)` of a struct built in BUILD.

class N-Obj is repr('CPointer') { }
class Rgba is repr('CStruct') { has num64 $.r; has num64 $.a }

sub make-handle() {
    my $s = Rgba.new(:r(0.5e0), :a(0.25e0));
    nativecast(N-Obj, $s)
}

my $h = make-handle();
my @churn = (1..2000).map({ Rgba.new(:r(9e0), :a(9e0)) });
my $back = nativecast(Rgba, $h);
is $back.r, 0.5e0, 'the field reads back after the struct went out of scope';
is $back.a, 0.25e0, 'every field survives';
