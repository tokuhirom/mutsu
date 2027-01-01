use Test;

# `.grep` looks for deleted elements before it answers the containers of the
# ones that matched. It read the array for that while another thread was
# shrinking it, and died with "range start index 53 out of range for slice of
# length 0", crashed, or stored a reference to a slot that was gone into the
# array itself, where the next access waited for its own lock. What the grep
# answers is not defined here; that it finishes is.

plan 2;

sub drive(@x, &read) {
    await (^8).map: -> $i {
        start {
            for ^400 -> $k {
                if    $i %% 2 { read(@x) }
                elsif $i == 1 { @x.push($k); @x.pop }
                elsif $i == 3 { @x[$k % 50] = $k }
                elsif $i == 5 { @x.unshift($k); @x.shift }
                else          { @x.append($k, $k); @x.splice(0, 2) }
            }
        }
    }
    True
}

# The slots `@x[$k % 50] = $k` skips are undefined, and comparing them warns.
CONTROL { when CX::Warn { .resume } }

my @a = ^20;
ok drive(@a, -> @x { @x.grep({ .defined && $_ > 3 }).elems }), 'a block';
my @b = ^20;
ok drive(@b, -> @x { @x.grep(Int).elems }), 'a type';
