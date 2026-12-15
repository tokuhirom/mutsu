use Test;

plan 14;

# A `$`-held hash (`my $h = %h`) is an itemized Hash. A method call on it reads
# through the item to the hash, except the methods that observe the container
# (`.raku`, `.perl`, `.item`, `.self`, `.VAR`). The method-site lane answers
# such a call through the plain Hash's row (#22219); these check that its
# answers stay those of the full call, warm (in a loop) and cold.

my %h = a => 1, b => 2;
my $h = %h;

# --- warm sites: each runs many times ----------------------------------------
{
    my $n = 0;
    $n += $h.elems for ^50;
    is $n, 100, '$h.elems in a loop';
    my @k;
    @k = $h.keys.sort for ^50;
    is @k.join(','), 'a,b', '$h.keys in a loop';
    my $v = 0;
    $v = $h.values.sum for ^50;
    is $v, 3, '$h.values in a loop';
}

# --- one site seeing a plain hash and an itemized one in turn ----------------
{
    my @r;
    for %h.item, {x => 1, y => 2, z => 3}, $h -> $r {
        @r.push: $r.elems;
    }
    is @r.join(','), '2,3,2', 'one site, itemized receivers of different sizes';
    sub count(\r) { r.elems }
    is (count(%h), count($h), count(%h), count($h)).join(','), '2,2,2,2',
        'one site, a plain and an itemized receiver alternately';
}

# --- the container's own methods are not read through ------------------------
{
    my @r;
    @r.push: $h.raku for ^3;
    is @r[2], '${:a(1), :b(2)}', '$h.raku in a loop keeps the container';
    my @i;
    @i.push: $h.item.raku for ^3;
    is @i[2], '${:a(1), :b(2)}', '$h.item in a loop keeps the container';
    my @s;
    @s.push: $h.self.raku for ^3;
    is @s[2], '{:a(1), :b(2)}', '$h.self in a loop is the hash itself';
    my @w;
    @w.push: $h.VAR.^name for ^3;
    is @w[2], 'Scalar', '$h.VAR in a loop is the Scalar';
}

# --- the hash is shared, not copied ------------------------------------------
{
    my %g = p => 1;
    my $g = %g;
    my @seen;
    for ^3 -> $i {
        %g{"k$i"} = $i;
        @seen.push: $g.elems;
    }
    is @seen.join(','), '2,3,4', 'a write to the hash shows through the item';
    $g<q> = 9;
    is %g.elems, 5, 'a write through the item reaches the hash';
}

# --- a user method on Hash still wins ----------------------------------------
{
    use MONKEY-TYPING;
    augment class Hash { method lane-probe() { 'user' } }
    my @r;
    @r.push: $h.lane-probe for ^3;
    is @r.join(','), 'user,user,user', 'an augmented Hash method on an itemized receiver';
}

# --- a Map and an empty hash ------------------------------------------------
{
    my $m = Map.new((a => 1, b => 2, c => 3));
    my $n = 0;
    $n = $m.elems for ^10;
    is $n, 3, '$m.elems on a $-held Map';
    my $e = {};
    my $b;
    $b = $e.Bool for ^10;
    is $b, False, '$e.Bool on an empty itemized hash';
}
