use Test;

# `DYNAMIC::<$y>` finds the file's `$y`, however the routines and blocks between
# the reader and the file are called.

plan 14;

sub r { DYNAMIC::<$y> }
sub through($n) { r() }
sub twice($n) { through($n) }
my $y = 1;

for ^2 {
    is through(1), 1, 'through a sub';
    is twice(1), 1, 'through two';
    is (sub { r() })(), 1, 'an anonymous sub';
    is (-> { r() })(), 1, 'a pointy block';
    is ({ r() })(), 1, 'a bare block';
    is (1, 2).map({ r() }).join, '11', 'a block handed to `.map`';
    is (1, 2).map(-> $n { through($n) }).join, '11', 'and through a sub';
}
