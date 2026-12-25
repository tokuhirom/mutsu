use Test;

# `&g(...)` through the frame's own `&g`: what the parameter of the routine
# in it binds, the argument hands over.
plan 12;

sub through(&g, @a) { g(@a[0]); @a }
is-deeply through(-> $x is rw { $x = 9 }, [1, 2]), [9, 2], 'an rw parameter writes the element';
is-deeply through(-> $x { $x + 1 }, [1, 2]), [1, 2], 'a read-only one does not';
is-deeply through({ $_ = 7 }, [1, 2]), [7, 2], 'the topic of a bare block does';
is-deeply through(-> \x { x = 5 }, [1, 2]), [5, 2], 'a raw one does';

my @log;
my @blocks = -> $x is rw { $x++ }, -> $x { @log.push($x) }, { $_ *= 10 };
for |@blocks, |@blocks -> &g {
    my @b = 1, 2;
    g(@b[1]);
    @log.push(@b[1]);
}
is-deeply @log, [3, 2, 2, 20, 3, 2, 2, 20], 'the variable asked is the current one';

sub slipped(&g, @a) { g(|@a); @a }
is-deeply slipped(-> $x is rw, $y { $x = $y }, [1, 2]), [2, 2], 'elements slipped into an rw parameter';
is-deeply slipped(-> $x, $y { $x + $y }, [1, 2]), [1, 2], 'and into read-only ones';

my &later;
sub use-later(@a) { &later(@a[0]); @a }
&later = -> $x is rw { $x = 'set' };
is-deeply use-later([1]), ['set'], 'a variable of the outer scope';

sub inner-wins(@a) { my &h = -> $x is rw { $x = 'inner' }; h(@a[0]); @a }
sub h($x) { 'outer' }
is-deeply inner-wins([1]), ['inner'], 'a `my &h` over a sub of that name';

multi sub m(Int $x is rw) { $x = 0 }
multi sub m(Str $x) { $x }
is-deeply through(&m, [4]), [0], 'a multi with an rw candidate';

my %h = k => 1;
sub key(&g) { g(%h<k>); %h<k> }
is key(-> $v is rw { $v = 3 }), 3, 'a hash element';
is-deeply (^3).map(-> $i { my @c = $i; my &w = $i %% 2 ?? -> $x is rw { $x += 10 } !! -> $x { $x }; w(@c[0]); @c[0] }).List, (10, 1, 12), 'in a .map block';
