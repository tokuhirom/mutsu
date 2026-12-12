use Test;
use MONKEY-SEE-NO-EVAL;

# In a pattern interpolated at run time (`<$p>`), `$` glued to a code block
# (`${ ... }`) is the end-of-string anchor followed by the block: Raku has no
# `${...}` variable form (#21408).

plan 6;

my $p = q[a${ 1 }];
is ~("ba" ~~ /<$p>/), 'a', 'anchor glued to a code block';
my $q = q[a$ { 1 }];
is ~("ba" ~~ /<$q>/), 'a', 'anchor, space, code block';
nok "ab" ~~ /<$p>/, 'the glued anchor still anchors';

my $IDX = 0;
my $s = q['/c'] ~ q[${ $IDX = 9 }];
'/c' ~~ /^<$s>/;
is $IDX, 9, 'the glued code block runs';

is ~("ba" ~~ /a${ 1 }/), 'a', 'a literal pattern agrees';

throws-like 'my $x = "a"; "ba" ~~ /${x}/', X::Obsolete,
    'a braced identifier is still the obsolete Perl 5 form';
