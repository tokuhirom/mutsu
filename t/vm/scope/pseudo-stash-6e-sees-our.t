use v6.e.PREVIEW;
use Test;

# From 6.e on, `::` and `LEXICAL::` find what `OUR::` holds (#24339).
plan 7;

OUR::<$undeclared> = 'on OUR';
is ::<$undeclared>, 'on OUR', '::<$x> of a variable that is only in OUR';
is LEXICAL::<$undeclared>, 'on OUR', 'LEXICAL::<$x>';
ok ::<$undeclared>:exists, ':exists';
{ is ::<$undeclared>, 'on OUR', 'from a nested block' }
nok ::<$nowhere>:exists, 'a variable that is nowhere';
ok ::<Int>:exists, 'the setting is still there';

{ our $of-a-block = 5; }
is ::<$of-a-block>, 5, 'an `our` variable of a block that is left';
