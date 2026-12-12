use Test;
use lib 't/lib';

# `my token NAME is export(:TAG)` inside a grammar body is exported under its
# tags, as it is from a module body (#21393, US-ASCII). Expected answers are
# rakudo 2026.11's.

plan 3;

{
    use GrammarBodyTokenExport :UC;
    is ~("x" ~~ /<ALPHA>/), 'x', 'a token exported under :UC matches';
    is ~("3" ~~ /<DIG>/), '3', 'a second token under the same tag';
}

{
    use GrammarBodyTokenExport :POSIX;
    is ~("y" ~~ /<ALPHA>/), 'y', 'the same token under its other tag';
}
