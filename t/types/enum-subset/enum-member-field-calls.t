use Test;

# `.value`, `.key`, `.Int`, `.Numeric` and `.Str` on an enum member. Each is
# called in a loop, so that whatever the call site remembers is used.

plan 26;

sub thrice(&f) { (f() for ^3).join('|') }

enum Color <Red Green Blue>;
enum Size (Small => 10, Large => 20);
enum Word (Yes => 'y', No => 'n');
my Array enum Rows (First => [1, 2], Second => [3]);

my $c = Green;
is thrice({ $c.value }), '1|1|1', '.value';
is thrice({ $c.key }), 'Green|Green|Green', '.key';
is thrice({ $c.Int }), '1|1|1', '.Int';
is thrice({ $c.Numeric }), '1|1|1', '.Numeric';
is thrice({ $c.Str }), 'Green|Green|Green', '.Str';
is $c.value.^name, 'Int', '.value of a numeric member is an Int';
is $c.Int.^name, 'Int', '.Int is no longer a member';
is $c.Str.^name, 'Str', '.Str is a Str';
is thrice({ Color::Blue.value }), '2|2|2', 'on the member itself';
is thrice({ Large.key ~ Large.value }), 'Large20|Large20|Large20', 'given values';

my $w = Yes;
is thrice({ $w.value }), 'y|y|y', '.value of a Str member';
is thrice({ $w.Str }), 'y|y|y', '.Str of a Str member is its value';
is $w.key, 'Yes', '.key of a Str member';
enum Digits (Forty => '40');
my $d = Forty;
is thrice({ $d.Int }), '40|40|40', '.Int of a Str member reads the number';
my $r = Second;
is-deeply $r.value, [3], '.value of a typed enum';

is (Red, Small, Yes, Blue).map(*.value).join(' '), '0 10 y 2', 'one site, several enums';
is (Red, 'k' => 5, Large).map(*.value).join(' '), '0 5 20', 'one site, members and a pair';

is Order::Less.value, -1, 'a built-in enum';
my $o = 3 <=> 2;
is thrice({ $o.key ~ $o.value }), 'More1|More1|More1', 'what an operator answers';

role Named { method value { 'role value' }; method extra { 'extra' } }
enum Plain does Named <P1 P2>;
my $p = P2;
is thrice({ $p.value }), 'role value|role value|role value', 'a role of the enum answers first';
is thrice({ $p.key }), 'P2|P2|P2', 'and leaves the other methods';

role Shout { method key { 'LOUD' } }
my $m = Red but Shout;
is thrice({ $m.key }), 'LOUD|LOUD|LOUD', 'a role mixed into the member';

sub raw($x is raw) { $x }
is raw($c.value), 1, 'as an argument of a raw parameter';
my $bound := $c.value;
is $bound, 1, 'bound to a name';
dies-ok { $bound = 5 }, 'and not writable';

my $sum = 0;
for ^3 { $sum += Color($_).value }
is $sum, 3, 'on a member looked up by value';
