use Test;

# A store through three or more subscripts writes the innermost container of a
# shared one: no write of another thread is lost and nothing crashes (#25077).
# The containers on the way exist before the threads start. (Rakudo itself does
# not survive threads that add keys to one Hash, as the third block does.)

plan 5;

my constant THREADS = 12;
my constant STORES = 40;
my constant ALL = THREADS * STORES;

sub from-all-threads(&store) {
    await (^THREADS).map: -> $t {
        start { for ^STORES -> $k { store($t * STORES + $k) } }
    }
}

{
    my %h = k => { l => [] };
    sub put($i) { %h<k><l>[$i] = 1 }
    from-all-threads(&put);
    is %h<k><l>.grep(*.defined).elems, ALL, '%h<k><l>[$i] = 1 keeps every write';
}

{
    my @a = [[], []], [];
    sub put($i) { @a[0][1][$i] = 1 }
    from-all-threads(&put);
    is @a[0][1].grep(*.defined).elems, ALL, '@a[0][1][$i] = 1 keeps every write';
}

{
    my $s = { k => [0, 0, {}] };
    sub put($i) { $s<k>[2]{$i} = 1 }
    from-all-threads(&put);
    is $s<k>[2].elems, ALL, '$s<k>[2]{$i} = 1 keeps every write';
}

{
    my %h = a => { b => { c => [] } };
    sub put($i) { %h<a><b><c>[$i] = $i }
    from-all-threads(&put);
    is-deeply %h<a><b><c>.List, (^ALL).List, 'four subscripts store each value in its element';
}

# With a second thread around, a store that makes its own way still does.
{
    my %h = seen => Any;
    %h<seen><x>[1] = 'made';
    %h<new>[2]<y> = 'too';
    is-deeply (%h<seen><x>[1], %h<new>[2]<y>), ('made', 'too'),
        'missing containers on the way are made';
}
