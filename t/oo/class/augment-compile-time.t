use Test;

# `augment` without `use MONKEY-TYPING` is refused when the program is compiled,
# not when the statement runs (#25235).

plan 14;

constant Refused = X::Syntax::Augment::WithoutMonkeyTyping;
my $ran = 0;

throws-like '$ran = 1; augment class Int { method zz1 { 3 } }', Refused, 'at the top level';
is $ran, 0, 'nothing ran';
throws-like '$ran = 1; { augment class Int { method zz2 { 3 } } }', Refused, 'in a block';
is $ran, 0, 'nothing ran';
throws-like '$ran = 1; sub f { augment class Int { method zz3 { 3 } } }', Refused,
    'in a routine nobody calls';
is $ran, 0, 'nothing ran';
throws-like '$ran = 1; { use MONKEY-TYPING; }; augment class Int { method zz4 { 3 } }', Refused,
    'after the block of the pragma';
is $ran, 0, 'nothing ran';
throws-like '$ran = 1; use MONKEY-TYPING; no MONKEY-TYPING; augment class Int { method zz5 { 3 } }',
    Refused, 'after no MONKEY-TYPING';
throws-like 'augment class { }', Refused, 'the pragma is asked for before a name';
throws-like 'use MONKEY-TYPING; augment class { }', X::Anon::Augment, 'and then the name';

is EVAL('use MONKEY-TYPING; { augment class Int { method zz6 { 6 } } }; 1.zz6'), 6,
    'the pragma reaches a nested block';
is EVAL('use MONKEY; augment class Int { method zz7 { 7 } }; 1.zz7'), 7, 'use MONKEY allows it';
is EVAL('use MONKEY-TYPING; "{ augment class Int { method zz8 { 8 } }; 1.zz8 }"'), '8',
    'and so does the pragma around an interpolated block';
