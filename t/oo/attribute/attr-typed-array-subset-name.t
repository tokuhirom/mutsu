# A typed `@` attribute whose element type is a subset named like a core
# type: the short store path may not take the name for the core type
# (ADR-22989). In its own file, as one such subset turns that path off for the
# whole program.
use Test;

plan 3;

my subset Str of Any where { !.defined || $_ ~~ Int };
class Own { has Str @.v; method put($x) { @!v = $x, 1; @!v.join(',') } }

my $w = Own.new;
my $last;
$last = $w.put($_) for ^400;
is $last, '399,1', 'the subset is the one asked';
dies-ok { $w.put('no') }, 'and refuses what it excludes';
is $w.put(7), '7,1', 'and works after the refusal';
