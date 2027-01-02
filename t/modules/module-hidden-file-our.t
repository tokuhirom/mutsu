use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use BlockBesideOur;

# A block in a routine of a module declares an array or a hash under the name
# of the file's `our`: every edit in the block is of its own.

my %h = p => 1;
my @a = 91, 92;
my &taken = { %h.raku ~ @a.raku };

my @expected =
    'my Int %h = i => 1; %h<i>:delete', '', 'k1|1 2',
    'my Int %h = i => 1; %h<i>:delete', '', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i>:delete', '', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i> = 2', 'i2', 'k1|1 2',
    'my Int %h = i => 1; %h<i> = 2', 'i2', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i> = 2', 'i2', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i>++', 'i2', 'k1|1 2',
    'my Int %h = i => 1; %h<i>++', 'i2', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i>++', 'i2', 'k1 w6|1 2',
    'my Int %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1|1 2',
    'my Int %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1 w6|1 2',
    'my Int %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1 w6|1 2',
    'my Int %h = i => 1; %h = z => 3', 'z3', 'k1|1 2',
    'my Int %h = i => 1; %h = z => 3', 'z3', 'k1 w6|1 2',
    'my Int %h = i => 1; %h = z => 3', 'z3', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i>:delete for 1', '', 'k1|1 2',
    'my Int %h = i => 1; %h<i>:delete for 1', '', 'k1 w6|1 2',
    'my Int %h = i => 1; %h<i>:delete for 1', '', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>:delete', '', 'k1|1 2',
    'my %h = i => 1; %h<i>:delete', '', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>:delete', '', 'k1 w6|1 2',
    'my %h = i => 1; %h<i> = 2', 'i2', 'k1|1 2',
    'my %h = i => 1; %h<i> = 2', 'i2', 'k1 w6|1 2',
    'my %h = i => 1; %h<i> = 2', 'i2', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>++', 'i2', 'k1|1 2',
    'my %h = i => 1; %h<i>++', 'i2', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>++', 'i2', 'k1 w6|1 2',
    'my %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1|1 2',
    'my %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1 w6|1 2',
    'my %h = i => 1; %h.push("q" => 4)', 'i1 q4', 'k1 w6|1 2',
    'my %h = i => 1; %h = z => 3', 'z3', 'k1|1 2',
    'my %h = i => 1; %h = z => 3', 'z3', 'k1 w6|1 2',
    'my %h = i => 1; %h = z => 3', 'z3', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>:delete for 1', '', 'k1|1 2',
    'my %h = i => 1; %h<i>:delete for 1', '', 'k1 w6|1 2',
    'my %h = i => 1; %h<i>:delete for 1', '', 'k1 w6|1 2',
    'my Int @a = 7, 8; @a[*-1]:delete', '7', 'k1|1 2',
    'my Int @a = 7, 8; @a[*-1]:delete', '7', 'k1|6 2',
    'my Int @a = 7, 8; @a[*-1]:delete', '7', 'k1|6 2',
    'my Int @a = 7, 8; @a.pop', '7', 'k1|1 2',
    'my Int @a = 7, 8; @a.pop', '7', 'k1|6 2',
    'my Int @a = 7, 8; @a.pop', '7', 'k1|6 2',
    'my Int @a = 7, 8; @a[0]++', '8 8', 'k1|1 2',
    'my Int @a = 7, 8; @a[0]++', '8 8', 'k1|6 2',
    'my Int @a = 7, 8; @a[0]++', '8 8', 'k1|6 2',
    'my Int @a = 7, 8; @a = 3, 4', '3 4', 'k1|1 2',
    'my Int @a = 7, 8; @a = 3, 4', '3 4', 'k1|6 2',
    'my Int @a = 7, 8; @a = 3, 4', '3 4', 'k1|6 2',
    'my Int @a = 7, 8; @a.splice(0, 1)', '8', 'k1|1 2',
    'my Int @a = 7, 8; @a.splice(0, 1)', '8', 'k1|6 2',
    'my Int @a = 7, 8; @a.splice(0, 1)', '8', 'k1|6 2',
    'my Int @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|1 2',
    'my Int @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|6 2',
    'my Int @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|6 2',
    'my @a = 7, 8; @a[*-1]:delete', '7', 'k1|1 2',
    'my @a = 7, 8; @a[*-1]:delete', '7', 'k1|6 2',
    'my @a = 7, 8; @a[*-1]:delete', '7', 'k1|6 2',
    'my @a = 7, 8; @a.pop', '7', 'k1|1 2',
    'my @a = 7, 8; @a.pop', '7', 'k1|6 2',
    'my @a = 7, 8; @a.pop', '7', 'k1|6 2',
    'my @a = 7, 8; @a[0]++', '8 8', 'k1|1 2',
    'my @a = 7, 8; @a[0]++', '8 8', 'k1|6 2',
    'my @a = 7, 8; @a[0]++', '8 8', 'k1|6 2',
    'my @a = 7, 8; @a = 3, 4', '3 4', 'k1|1 2',
    'my @a = 7, 8; @a = 3, 4', '3 4', 'k1|6 2',
    'my @a = 7, 8; @a = 3, 4', '3 4', 'k1|6 2',
    'my @a = 7, 8; @a.splice(0, 1)', '8', 'k1|1 2',
    'my @a = 7, 8; @a.splice(0, 1)', '8', 'k1|6 2',
    'my @a = 7, 8; @a.splice(0, 1)', '8', 'k1|6 2',
    'my @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|1 2',
    'my @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|6 2',
    'my @a = 7, 8; @a[0, 1] = 8, 9', '8 9', 'k1|6 2',;

plan 2 * @expected / 3 + 2;

for routines() Z @expected.rotor(3) -> (&routine, ($name, $block, $file)) {
    is routine(), $block, "$name: the block's variable";
    is state-of(), $file, "$name: the file's";
    reset;
}

# A typed `my` does not give its type to the file's variable.
typed-beside;
is put-strings(), 'k1 sy|1 2 x', 'a typed variable of a routine';
is taken(), '{:p(1)}[91, 92]', "the program's variables";
