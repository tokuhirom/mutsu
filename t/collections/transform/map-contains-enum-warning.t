use Test;

# #20971: `Map.contains` with an enum needle reaches the pure row through the
# interpreter's method dispatch; its "look at its .Str representation"
# warning must be settled at the call site, not unwind out of the enclosing
# routine (which abandoned the rest of the body).

plan 5;

enum Color (black => 0, red => 1);

sub contains-in-sub { my $r = quietly Map.new((red => 1)).contains(red); "body ran: $r" }
is contains-in-sub(), 'body ran: True', 'routine body continues after the warning';

{
    my @caught;
    sub g { my $r = Map.new((red => 1)).contains(red); "g got $r" }
    my $got = g();
    is $got, 'g got True', 'CONTROL .resume continues the routine';
    is @caught.elems, 1, 'the warning reaches the CONTROL handler once';
    like @caught[0], /'Applying \'.contains\' to a Map'/, 'with the Map advice';
    CONTROL { when CX::Warn { @caught.push: .message; .resume } }
}

my subset Accepted of Str where { Color.enums.contains($_) };
sub takes-accepted(Accepted $x) { "accepted $x" }
is (quietly takes-accepted('red')), 'accepted red',
    'a where block calling Map.contains(enum) still returns its answer';
