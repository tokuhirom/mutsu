use Test;

# ADR-21132 D1: `Mu.WHO` is a frame row. On a pseudo-package the VM's
# call-method ops build the stash from the calling frame's locals; every other
# entry runs the frame-free fallback.

plan 9;

my $x = 1;
my $name = 'WHO';

is MY.WHO.^name, 'PseudoStash', 'MY.WHO is a PseudoStash';
is MY.WHO<$x>, 1, "MY.WHO lists the frame's local";
is MY."$name"().^name, 'PseudoStash', 'a quoted method name reaches the same row';
is MY."$name"()<$x>, 1, "and lists the frame's local";

sub inner { my $y = 7; MY.WHO<$y> }
is inner(), 7, "MY.WHO inside a routine lists the routine's local";

is MY.^find_method('WHO')(MY).^name, 'PseudoStash',
    '.^find_method reaches the row through its fallback';

is OUR.WHO.^name, 'Stash', 'OUR.WHO is a Stash';
is Int.WHO.^name, 'Stash', 'a type object answers its Stash';
is 42.WHO.^name, 'Stash', 'a value answers its type\'s Stash';
