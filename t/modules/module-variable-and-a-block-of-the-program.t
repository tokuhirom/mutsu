use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use CalledBlocks;

# A block's own variable ends with the block: after it the name means the
# program's variable again, in a sub called directly or as `&f`, by the program
# or by a module. The same in a block that stands inside a block given to a
# module.

my $n = 1;
my %h = k => 1;
my @a = 1, 2;
my $reader = { ($n, %h, @a) };
sub fresh { $n = 1; %h = k => 1; @a = 1, 2 }

my @subs =
    'if, scalar' => (sub { if 1 { my $n = [1]; $n[0]++; $n[1] = 3 }; $n++; $n }, 2),
    'bare, scalar' => (sub { { my $n = { a => 1 }; $n<a>++; $n<b> = 3 }; $n }, 1),
    'for, scalar' => (sub { for 1, 2 { my $n = [1]; $n.push(4); my $q = { $n[0]++ }; $q() }; $n++; $n }, 2),
    'given, scalar' => (sub { given 3 { my $n = $_; $n .= succ }; $n .= succ; $n }, 2),
    'while, array' => (sub { while True { my @a = 5; @a[2] = 1; last }; @a[0]++; @a.push(9); @a.join(' ') }, '2 2 9'),
    'for, array' => (sub { for 1, 2 { my @a = 5 }; @a[0]++; @a.join(' ') }, '2 2'),
    'for, push' => (sub { for 1, 2 { my @a = 5 }; @a.push(3); @a[0] = 7; @a.join(' ') }, '7 2 3'),
    'if, array' => (sub { if 1 { my @a = 5 }; @a[0]++; @a.join(' ') }, '2 2'),
    'bare, array' => (sub { { my @a = 5 }; @a[0]++; @a.join(' ') }, '2 2'),
    'do, array' => (sub { do { my @a = 7; @a[0] = 1 }; @a = 3, 4; @a.join(' ') }, '3 4'),
    'if, hash' => (sub { if 1 { my %h = z => 1; %h<y><x> = 1 }; %h<k>++; %h<m><n> = 2; %h.keys.sort.join(' ') ~ %h<k> }, 'k m2'),
    'for, hash' => (sub { for 1, 2 { my %h; %h<k> = 5 }; %h<z>++; %h.keys.sort.join(' ') ~ %h<k> }, 'k z1'),
    'map after while' => (sub { while True { my %h = i => 1; last }; (1,).map({ %h<d><e> = 1 }).eager; %h.keys.sort.join(' ') }, 'd k'),
;

my $state = module-state;
for @subs -> (:key($name), :value(($code, $expected))) {
    for 'called' => { $code() }, 'passed' => { call-it($code) },
        'attribute' => { Keeper.new(cb => $code).attr }, 'getter' => { Keeper.new(cb => $code).getter } {
        fresh;
        is .value.(), $expected, "$name, {.key}";
    }
}

sub after-if { if 1 { my $n = [1]; $n[0]++ }; $n++; $n }
sub after-while { while True { my @a = 5; last }; @a[0]++; @a.join(' ') }
sub after-for { for 1, 2 { my %h; %h<k> = 1 }; %h<z>++; %h.keys.sort.join(' ') }
for 'name' => { (after-if, after-while, after-for) }, 'code' => { (&after-if, &after-while, &after-for).map({ .() }).List },
    'module' => { (&after-if, &after-while, &after-for).map({ call-it($_) }).List },
    'attribute' => { (&after-if, &after-while, &after-for).map({ Keeper.new(cb => $_).attr }).List } {
    fresh;
    is-deeply .value.(), (2, '2 2', 'k z'), "subs of the program, called by {.key}";
}

fresh;
for <attr getter> -> $way {
    fresh;
    Keeper.new(cb => { { $n .= succ }() })."$way"();
    Keeper.new(cb => { { $n += 20 }() })."$way"();
    Keeper.new(cb => { { %h<q>++ }() })."$way"();
    Keeper.new(cb => { { %h<a> = 1 }() })."$way"();
    Keeper.new(cb => { { %h.push: 'z' => 1 }() })."$way"();
    is $n, 22, "$way: a scalar in a block inside the block";
    is %h.keys.sort.join(' '), 'a k q z', "$way: a hash there";
    Keeper.new(cb => { (1,).map({ %h<m>++; $n .= succ }).eager })."$way"();
    Keeper.new(cb => { my $q = { %h<m>++; $n .= succ }; $q() })."$way"();
    is ($n, %h<m>).join(' '), '24 2', "$way: in a block for map, and in one from a variable";
    Keeper.new(cb => { { my $n = 60; $n = $n + 1 }; { $n .= succ }() })."$way"();
    Keeper.new(cb => { { my %h }; { %h<m>++ }() })."$way"();
    is ($n, %h<m>).join(' '), '25 3', "$way: after a block that has its own";
}
is module-state, $state, 'the module\'s variables are as they were';

reset-b; is started, '[1, 2, 7]', 'a module: after a block of start';
reset-b; is called, '[1, 2, 7]', 'after a block from a variable';
reset-b; is mapped, '[2, 2, 7]', 'after a block for map';
reset-b; is scalar, 101, 'a scalar after a block of start';

# A class declared in a block that is called owns what its body creates.
call-it {
    my class Made {
        my $m = BEGIN method () { @!l.push(1); @!l };
        has @.l;
        method run { $m(self) }
    }
    is-deeply Made.new(l => [5]).run, [5, 1], 'a method value made in a class in a block';
};

done-testing;
