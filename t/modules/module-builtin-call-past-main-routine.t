use Test;
use lib $?FILE.IO.parent(2).add('lib').Str;
use MainShadowMake;

# #19976: a script's own `sub make` (or `sub join`) is hidden from a module,
# whose `make %hash` reaches the builtin. The builtin got the argument's
# variable reference instead of its value, and stored that as the `.ast`
# (App::RaCoCo's t/19-configuration). Checked against rakudo.

plan 5;

sub make(|c) { 'the script make' }
sub join(|c) { 'the script join' }

is parse("a=1\nb=2\n"){'a'}, '1', 'a subscript on the result of a module action chain';
is-deeply parse("a=1\n"), %(a => '1'), 'the .ast is the hash itself';
is parse("a=1\n").^name, 'Hash', '... not a variable reference';
is joined(1, 2, 3), '1,2,3', "a module's join reaches the builtin";
is make(42), 'the script make', "the script's own make still answers its calls";
