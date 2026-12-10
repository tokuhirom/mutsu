use Test;

# A `Pkg::{ ... }` stash subscript holds a semilist, as an ordinary hash
# subscript does (#20846).

plan 3;

my $k = '&tb-foo';
OUR::{ S/ ^ ('&'?) [ 'tb-' | 'TB_' ] /$0/ given $k } = 1;
is OUR::<&foo>, 1, 'a statement modifier inside an OUR:: subscript';

package P { our $x = 5; our $y = 6 }
is P::{ '$' ~ $_ given 'x' }, 5, 'a statement modifier inside a named stash subscript';
is-deeply P::{'$x', '$y'}, (5, 6), 'a list subscript slices the stash';
