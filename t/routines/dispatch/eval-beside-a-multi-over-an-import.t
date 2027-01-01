use lib 't/lib';
use Test;
use PlainSubOverMulti;

plan 19;

# A `multi` of a block or a routine hides an imported plain sub of its name
# from an EVAL and a by-name lookup there too (#26102).

is -> { multi sub over($x = 0) { "own$x" }; EVAL("over(7)") }(), 'own7', 'in a pointy block';
sub f { multi sub over($x = 0) { "own$x" }; EVAL("over(7)") }
is f(), 'own7', 'in a routine';
is f(), 'own7', '... and again';
is EVAL("over(3)"), 'imported3', 'the import outside';
{
    multi over($x) { "own$x" }
    is EVAL("over(7)"), 'own7', 'in a bare block, after the candidate';
    { is EVAL("EVAL('over(8)')"), 'own8', 'an EVAL in an EVAL, a block further in' }
    is ::('&over')(3), 'own3', 'a by-name lookup';
    is MY::<&over>(3), 'own3', 'MY::';
}
is ::('&over')(3), 'imported3', 'the by-name lookup outside';

sub two { multi over(Int $x) { "int$x" }; multi over(Str $x) { "str$x" }; EVAL("over(7) ~ over('a')") }
is two(), 'int7stra', 'two candidates';
sub only-int { multi over(Int $x) { "int$x" }; EVAL("over('s')") }
dies-ok { only-int() }, 'the import is no candidate of the family';
sub with-proto { proto over(|) {*}; multi over(Int $x) { "int$x" }; EVAL("over(7)") }
is with-proto(), 'int7', 'a proto of its own';
sub closed($n) { multi over($x) { "own$n$x" }; EVAL("over(7)") }
is closed(1) ~ closed(2), 'own17own27', 'each activation closes over its variables';
class C { method m { multi sub over($x) { "c$x" }; EVAL("over(7)") } }
is C.m, 'c7', 'in a method';
is (1, 2).map({ multi over($x) { "own$x" }; EVAL("over($_)") }).join(','), 'own1,own2', 'in a `.map` block';

# A routine called from there is outside it.
sub outside { EVAL("over(1)") }
sub by-name { ::('&over')(1) }
sub calls { multi over($x) { "own$x" }; outside() ~ by-name() }
is calls(), 'imported1imported1', 'a routine called from there reads its own scope';
sub dies { multi over($x) { "own$x" }; die 'e' }
try dies();
is EVAL("over(1)"), 'imported1', '... and so does the unit after a routine that died';

# A `use` nearer than the `multi` wins.
sub nearer { multi over($x) { "own$x" }; my $in = do { use PlainSubOverMulti; EVAL("over(1)") }; $in ~ EVAL("over(2)") }
is nearer(), 'imported1own2', 'a `use` in a block nearer than the candidate';
multi beside($x) { "main$x" }
is EVAL("beside(1) ~ over(1)"), 'main1imported1', 'another family beside the import';
