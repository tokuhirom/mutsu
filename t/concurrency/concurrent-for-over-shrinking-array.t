use Test;

# `for @x` over an array that other threads grow and shrink (#23312). The loop
# kernel looked at the array's first item before it asked whether another
# thread was live, and died with "range start index 51 out of range for slice
# of length 0". Raku defines no answer for this unsynchronized program; the
# test pins mutsu's guarantee that it finishes without a panic.

plan 2;

sub count(@x) { my $n = 0; $n++ for @x; $n }

sub go(@x) {
    await (^8).map: -> $i {
        start {
            for ^400 -> $k {
                if $i %% 2    { count(@x) }
                elsif $i == 1 { @x.push($k); @x.pop }
                elsif $i == 3 { @x[$k % 50] = $k }
                elsif $i == 5 { @x.unshift($k); @x.shift }
                else          { @x.append($k, $k); @x.splice(0, 2) }
            }
        }
    }
}

is count([1, 2, 3]), 3, 'the loop counts before any thread exists';
lives-ok {
    for ^30 { my @b = ^20; go(@b) }
}, 'a loop over an array other threads restructure finishes';
