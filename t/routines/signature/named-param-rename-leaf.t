use Test;

# A renamed named parameter's leaf (`:color(:$colour)`) is mirrored into the
# env only when a name-based reader exists (#7573). Each reader below must still
# see the bound value.

plan 8;

sub plain(:color(:$colour)) { $colour + 1 }
is plain(:color(41)), 42, 'leaf bound through the wrapper name';
is plain(:colour(41)), 42, 'leaf bound through its own name';
sub unset(:color(:$colour)) { $colour.^name }
is unset(), 'Any', 'unsupplied leaf reads as Any';

{
    use MONKEY-SEE-NO-EVAL;
    sub ev(:color(:$colour)) { EVAL '$colour' }
    is ev(:color(7)), 7, 'EVAL reads the leaf by name';
}

sub sym(:color(:$colour)) { ::('$colour') }
is sym(:color(8)), 8, 'a symbolic lookup reads the leaf';

sub clo(:color(:$colour)) { -> { $colour * 2 } }
is clo(:color(5))(), 10, 'a closure captures the leaf';

sub chain(:mil(:milli(:$millis))) { $millis }
is chain(:mil(3)), 3, 'a nested rename chain binds the innermost leaf';

my $s = 0;
sub hot(:color(:$colour)) { $colour + 1 }
$s += hot(:color($_)) for ^1000;
is $s, 500500, 'repeated calls rebind the leaf each time';
