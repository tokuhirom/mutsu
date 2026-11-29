use Test;

# An itemized Array (what a `$`-variable holds) used as a hash subscript is
# ONE key, also on the `:=` bind path: the bind yields the element container,
# not a slice. TOML::Thumb's `walk-key` relies on this.

plan 6;

{
    my %h = b => 1;
    my $a = ['b'];
    my $r := %h{$a};
    is $r.VAR.^name, 'Scalar', 'bind to %h{$itemized-array} is the element container';
    $r = 5;
    is %h<b>, 5, 'writing through it updates the hash';
}

{
    my %h;
    my $a = ['k'];
    my $r := %h{$a};
    $r = 7;
    is-deeply %h, { k => 7 }, 'a missing key autovivifies on write';
}

{
    sub walk-key($ptr is rw, $cap) {
        for $cap<key> { $ptr := $ptr{ $_ } }
        return-rw $ptr;
    }
    my $h = {};
    walk-key($h, { key => ['b'] }) = 2;
    is-deeply $h, { b => 2 }, 'return-rw of a rebound rw param keyed by an itemized array';
}

{
    my %h = a => 1, b => 2;
    my $r := %h{['a', 'b']};
    is $r.^name, 'List', 'a non-itemized array subscript is still a slice';
    is-deeply $r, (1, 2), 'slice values';
}
