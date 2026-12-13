use lib $?FILE.IO.parent(2).add('lib').Str;
use Test;

# `&name(...)` where `term:<&name>` is declared calls what the term returns;
# it used to parse as a call of a routine named `name` ("Unknown function").
# And a frame's `.code` from `callframe` is the routine itself, so it can be
# called (Self::Recursion's `&_` recurses through `callframe(1).code`); it
# was a body-less stand-in ("Code object has no compiled body").
# Checked against rakudo.

plan 6;

sub term:<&twice> { -> $x { $x * 2 } }
is &twice(3), 6, 'a sigil-spelled term followed by parens calls what it returns';
is (&twice)(4), 8, '...as the parenthesized term does';

sub here($n) { $n > 0 ?? callframe(0).code()($n - 1) !! 'done' }
is here(3), 'done', 'callframe(0).code is callable';

sub caller-code { callframe(1).code }
sub there($n) { $n > 0 ?? caller-code()($n - 1) !! 'done' }
is there(3), 'done', 'callframe(1).code is callable';
is caller-code().name, '<unit>', "the mainline's frame still names <unit>";

use SigilTermRecursion;
sub countdown($n) { $n >= 0 ?? ("$n", |&me($n - 1)) !! ('go',) }
is-deeply countdown(2), ('2', '1', '0', 'go'), 'an imported sigil term recurses through its caller';
