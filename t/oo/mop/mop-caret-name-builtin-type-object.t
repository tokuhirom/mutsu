use Test;

# `.^name` on a built-in type object reached through an expression
# (`42.WHAT`, `@a.of`) answers through the caret-name lane (#20195).
# These pin the answers the general dispatcher gave.

plan 12;

is 42.WHAT.^name, 'Int', 'Int value .WHAT.^name';
is 'x'.WHAT.^name, 'Str', 'Str value .WHAT.^name';
is (1, 2).WHAT.^name, 'List', 'List .WHAT.^name';
is Nil.WHAT.^name, 'Nil', 'Nil .WHAT.^name';

my Int @typed;
is @typed.of.^name, 'Int', 'typed array .of.^name';
is @typed.WHAT.^name, 'Array[Int]', 'a parameterized type keeps its name';

my $t = Hash;
is $t.^name, 'Hash', 'a built-in type object in a variable';

subset Small of Int where * < 10;
is Small.WHAT.^name, 'Small', 'a subset type object keeps the general entry';

enum Colour <red green>;
is red.WHAT.^name, 'Colour', 'an enum value type object';

role R { }
is R.WHAT.^name, 'R', 'a role type object';

# A rename through `.^set_name` is still seen.
Rat.^set_name('Ratty');
is 1.5.WHAT.^name, 'Ratty', '.^set_name on a built-in type renames its type object';

# A user `method ^name` added to a built-in type wins.
use MONKEY-TYPING;
augment class Num { method ^name($) { 'Floaty' } }
is 1e0.WHAT.^name, 'Floaty', 'a user ^name on a built-in type wins';
