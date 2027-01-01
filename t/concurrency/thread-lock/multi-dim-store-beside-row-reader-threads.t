use Test;

# A store through a multi-dimensional subscript locked the variable's container
# only. A thread that read a row handed out before (`@c[0][3; 1]` reads `@c[0]`
# first) locked that row alone, so the two met in it: a use after free.

plan 6;

sub beside(&store, &read) {
    my @threads = (^2).map: -> $t { start { store("value $t $_") for ^400 } };
    my @readers = (^3).map: { start { my $read = 0; for ^600 { $read++ if read().starts-with('value') }; $read } };
    await @threads;
    (await @readers).grep(* == 600).elems
}

my @c = [1, 2, 3, ["value a", "value b"]],;
is beside({ @c[*-1][3; *-1] = $_ }, { @c[0][3; 1] }), 3, 'a list of rows below a subscript';
is beside({ @c[0][3; 0] = $_ }, { @c[0][3; 0] }), 3, 'a row below a subscript';

my %d = k => [1, [["value x", 1], ["value y", 2]]];
is beside({ %d<k>[1; 0; 0] = $_ }, { %d<k>[1; 0; 0] }), 3, 'rows below a hash element';
is beside({ %d<k>[1; *; 0] = $_, $_ }, { %d<k>[1][0; 0] }), 3, 'a slice through the rows';

my %h = a => { b => { c => "value" } };
is beside({ %h{"a"; "b"; "c"} = $_ }, { %h<a>{"b"; "c"} }), 3, 'hashes';
is beside({ %h{"a"; "b"; "c"} = $_ }, { my $row = %h<a>; $row{"b"; "c"} }), 3, 'a row in a variable';
