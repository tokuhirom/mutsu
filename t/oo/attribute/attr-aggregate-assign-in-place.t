use Test;

# `@!x = ...` / `%!x = ...` assigns INTO the container the attribute holds
# (rakudo's Array.STORE / Hash.STORE): every holder of that container sees the
# new contents. Exercised in a TWEAK (attributive param slot, SetLocal form)
# and in a plain method (by-name form), repeated so a cached lane replays.

plan 22;

class C {
    has @.r;
    has %.h;
    has @.log;
    submethod TWEAK(:@!r) {
        my $before = @!r;
        @!r = @!r.map(* * 10);
        @!log.push: $before.join(',');
    }
    method reassign(*@new) {
        my $held = @!r;
        @!r = @new;
        $held.join(',');
    }
    method map-in-place {
        my $held = @!r;
        @!r = @!r.map(* + 1);
        $held.join(',');
    }
    method self-assign { @!r = @!r; @!r.join(',') }
    method hash-assign {
        my $held = %!h;
        %!h = a => 1, b => 2;
        $held.keys.sort.join(',');
    }
    method bound-alias {
        my $alias := @!r;
        @!r = 7, 8;
        $alias.join(',');
    }
}

for ^2 {
    my $c = C.new(r => [1, 2]);
    is $c.log.join(';'), '10,20', "TWEAK: a holder sees the store ($_)";
    is $c.r.join(','), '10,20', "TWEAK: the attribute holds the mapped values ($_)";
    is $c.reassign(5, 6), '5,6', "method: a holder sees a list store ($_)";
    is $c.map-in-place, '6,7', "method: a holder sees a map store ($_)";
    is $c.self-assign, '6,7', "self-assignment keeps the contents ($_)";
    is $c.bound-alias, '7,8', "a := alias sees the store ($_)";
    is $c.hash-assign, 'a,b', "a hash holder sees the store ($_)";
}

{
    my @src = 1, 2;
    my $c = C.new(r => @src);
    $c.reassign(9);
    is @src.join(','), '1,2', 'the constructor argument is not the attribute';
    my @other = 3, 4;
    my class D { has @.a; method set(@x) { @!a = @x } }
    my $d = D.new;
    $d.set(@other);
    $d.a.push(5);
    is @other.join(','), '3,4', 'a stored array is copied, not aliased';
    is $d.a.join(','), '3,4,5', 'the attribute took the copy';
}

{
    my $c = C.new(r => [1]);
    my $r = $c.r;
    $c.reassign(4, 5);
    is $r.join(','), '4,5', 'an accessor result observes a later store';
    is $c.r.elems, 2, 'the attribute has the new elements';
}

{
    my class E { has @.a; method put(*@x) { @!a = @x; self } }
    my $e = E.new;
    $e.put(1, Nil, 3);
    is $e.a.elems, 3, 'a Nil element is stored as an element';
}

{
    # An attributive parameter is the attribute's assignment: the caller's
    # container is copied, not aliased.
    my class F {
        has @.a;
        has %.h;
        submethod TWEAK(:@!a, :%!h) { }
        method grow { @!a.push(9); %!h<z> = 9; @!a = @!a.map(* + 1) }
    }
    my @src = 1, 2;
    my %src = x => 1;
    F.new(a => @src, h => %src).grow;
    is @src.join(','), '1,2', 'an attributive @ param does not alias the argument';
    is %src.keys.sort.join(','), 'x', 'an attributive % param does not alias the argument';
}
