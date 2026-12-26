use v6;
use Test;

# `my @c = @x` copies the array while other threads shift and splice it.
# Unsynchronized concurrent mutation has no defined answer in Raku, so this
# pins MUTSU's guarantee: every copy finishes. The specialized body of the
# block walked the live array and died with "range start index 50 out of range
# for slice of length 0" (#24331).

plan 3;

sub go(@x, &read) {
    await (^8).map: -> $i {
        start {
            for ^120 -> $k {
                if    $i %% 2 { read(@x) }
                elsif $i == 5 { @x.unshift($k); @x.shift }
                else          { @x.append($k, $k); @x.splice(0, 2) }
            }
        }
    }
}

my $finished = 0;
for ^12 {
    my @b = ^20;
    go(@b, -> @x { my @c = @x; @c.elems });
    $finished++;
}
is $finished, 12, 'copying an array that other threads restructure';

# The copy is the reader's own.
my @source = 1, 2, 3;
my @copies = await (^4).map: -> $i { start { my @c = @source; @c.push($i); @c.elems } };
is-deeply @copies, [4, 4, 4, 4], 'each thread pushes to its own copy';
is-deeply @source, [1, 2, 3], 'the source is unchanged';
