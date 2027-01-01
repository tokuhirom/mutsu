use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use BlockContainers;

# The `@a` a block declares is never the file's `@a`, whatever the block is and
# whatever is stored: after the block the sub's `@a` means the file's again, in
# the program and in a module. The expected values are Rakudo's.

my @a = 30, 40;
my $keep = { @a };

my @cases =
    'do-rev-push' => (sub { do { my @a = 51, 52; @a.=reverse }; @a.push(4); 1 }, '[30, 40, 4]'),
    'do-bind-asg' => (sub { do { my @a := [5]; @a[1]++ }; @a = 5, 6; 1 }, '[5, 6]'),
    'do-typed-rev' => (sub { do { my Int @a = 1, 2; @a.push(7) }; @a.=reverse; 1 }, '[40, 30]'),
    'do-push-md' => (sub { do { my @a = 51; @a.push(3) }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'do-md-none' => (sub { do { my @a = 51; @a[2;0] = 1 }; 1 }, '[30, 40]'),
    'do-die-elem' => (sub { do { my Int @a = 1, 2; @a[2;0] = 1 }; @a[0] = 3; 1 }, '[30, 40]'),
    'do-assign-start' => (sub { do { my @a = 9; @a = 8, 7; @a[0] }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'do-plain-push' => (sub { do { my @a = 5, 6; 1 }; @a.push(4); 1 }, '[30, 40, 4]'),
    'dov-rev-start' => (sub { my $r = do { my @a = 51, 52; @a.=reverse }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'dov-bind-push' => (sub { my $r = do { my @a := [5]; @a[1]++ }; @a.push(4); 1 }, '[30, 40, 4]'),
    'dov-typed-asg' => (sub { my $r = do { my Int @a = 1, 2; @a.push(7) }; @a = 5, 6; 1 }, '[5, 6]'),
    'dov-push-rev' => (sub { my $r = do { my @a = 51; @a.push(3) }; @a.=reverse; 1 }, '[40, 30]'),
    'dov-md-md' => (sub { my $r = do { my @a = 51; @a[2;0] = 1 }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'dov-die-none' => (sub { my $r = do { my Int @a = 1, 2; @a[2;0] = 1 }; 1 }, '[30, 40]'),
    'dov-assign-elem' => (sub { my $r = do { my @a = 9; @a = 8, 7; @a[0] }; @a[0] = 3; 1 }, '[3, 40]'),
    'dov-plain-start' => (sub { my $r = do { my @a = 5, 6; 1 }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'bare-rev-elem' => (sub { { my @a = 51, 52; @a.=reverse }; @a[0] = 3; 1 }, '[3, 40]'),
    'bare-bind-start' => (sub { { my @a := [5]; @a[1]++ }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'bare-typed-push' => (sub { { my Int @a = 1, 2; @a.push(7) }; @a.push(4); 1 }, '[30, 40, 4]'),
    'bare-push-asg' => (sub { { my @a = 51; @a.push(3) }; @a = 5, 6; 1 }, '[5, 6]'),
    'bare-md-rev' => (sub { { my @a = 51; @a[2;0] = 1 }; @a.=reverse; 1 }, '[40, 30]'),
    'bare-die-md' => (sub { { my Int @a = 1, 2; @a[2;0] = 1 }; @a[2;0] = 1; 1 }, '[30, 40]'),
    'bare-assign-none' => (sub { { my @a = 9; @a = 8, 7; @a[0] }; 1 }, '[30, 40]'),
    'bare-plain-elem' => (sub { { my @a = 5, 6; 1 }; @a[0] = 3; 1 }, '[3, 40]'),
    'if-rev-none' => (sub { if 1 { my @a = 51, 52; @a.=reverse }; 1 }, '[30, 40]'),
    'if-bind-elem' => (sub { if 1 { my @a := [5]; @a[1]++ }; @a[0] = 3; 1 }, '[3, 40]'),
    'if-typed-start' => (sub { if 1 { my Int @a = 1, 2; @a.push(7) }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'if-push-push' => (sub { if 1 { my @a = 51; @a.push(3) }; @a.push(4); 1 }, '[30, 40, 4]'),
    'if-md-asg' => (sub { if 1 { my @a = 51; @a[2;0] = 1 }; @a = 5, 6; 1 }, '[5, 6]'),
    'if-die-rev' => (sub { if 1 { my Int @a = 1, 2; @a[2;0] = 1 }; @a.=reverse; 1 }, '[30, 40]'),
    'if-assign-md' => (sub { if 1 { my @a = 9; @a = 8, 7; @a[0] }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'if-plain-none' => (sub { if 1 { my @a = 5, 6; 1 }; 1 }, '[30, 40]'),
    'for-rev-md' => (sub { for 1, 2 { my @a = 51, 52; @a.=reverse }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'for-bind-none' => (sub { for 1, 2 { my @a := [5]; @a[1]++ }; 1 }, '[30, 40]'),
    'for-typed-elem' => (sub { for 1, 2 { my Int @a = 1, 2; @a.push(7) }; @a[0] = 3; 1 }, '[3, 40]'),
    'for-push-start' => (sub { for 1, 2 { my @a = 51; @a.push(3) }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'for-md-push' => (sub { for 1, 2 { my @a = 51; @a[2;0] = 1 }; @a.push(4); 1 }, '[30, 40, 4]'),
    'for-die-asg' => (sub { for 1, 2 { my Int @a = 1, 2; @a[2;0] = 1 }; @a = 5, 6; 1 }, '[30, 40]'),
    'for-assign-rev' => (sub { for 1, 2 { my @a = 9; @a = 8, 7; @a[0] }; @a.=reverse; 1 }, '[40, 30]'),
    'for-plain-md' => (sub { for 1, 2 { my @a = 5, 6; 1 }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'map-rev-rev' => (sub { (1, 2).map({ my @a = 51, 52; @a.=reverse; 1 }).eager; @a.=reverse; 1 }, '[40, 30]'),
    'map-bind-md' => (sub { (1, 2).map({ my @a := [5]; @a[1]++; 1 }).eager; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'map-typed-none' => (sub { (1, 2).map({ my Int @a = 1, 2; @a.push(7); 1 }).eager; 1 }, '[30, 40]'),
    'map-push-elem' => (sub { (1, 2).map({ my @a = 51; @a.push(3); 1 }).eager; @a[0] = 3; 1 }, '[3, 40]'),
    'map-md-start' => (sub { (1, 2).map({ my @a = 51; @a[2;0] = 1; 1 }).eager; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'map-die-push' => (sub { (1, 2).map({ my Int @a = 1, 2; @a[2;0] = 1; 1 }).eager; @a.push(4); 1 }, '[30, 40]'),
    'map-assign-asg' => (sub { (1, 2).map({ my @a = 9; @a = 8, 7; @a[0]; 1 }).eager; @a = 5, 6; 1 }, '[5, 6]'),
    'map-plain-rev' => (sub { (1, 2).map({ my @a = 5, 6; 1 }).eager; @a.=reverse; 1 }, '[40, 30]'),
    'try-rev-asg' => (sub { try { my @a = 51, 52; @a.=reverse }; @a = 5, 6; 1 }, '[5, 6]'),
    'try-bind-rev' => (sub { try { my @a := [5]; @a[1]++ }; @a.=reverse; 1 }, '[40, 30]'),
    'try-typed-md' => (sub { try { my Int @a = 1, 2; @a.push(7) }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'try-push-none' => (sub { try { my @a = 51; @a.push(3) }; 1 }, '[30, 40]'),
    'try-md-elem' => (sub { try { my @a = 51; @a[2;0] = 1 }; @a[0] = 3; 1 }, '[3, 40]'),
    'try-die-start' => (sub { try { my Int @a = 1, 2; @a[2;0] = 1 }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'try-assign-push' => (sub { try { my @a = 9; @a = 8, 7; @a[0] }; @a.push(4); 1 }, '[30, 40, 4]'),
    'try-plain-asg' => (sub { try { my @a = 5, 6; 1 }; @a = 5, 6; 1 }, '[5, 6]'),
    'str-rev-push' => (sub { my $s = "{ my @a = 51, 52; @a.=reverse; 1 }"; @a.push(4); 1 }, '[30, 40, 4]'),
    'str-bind-asg' => (sub { my $s = "{ my @a := [5]; @a[1]++; 1 }"; @a = 5, 6; 1 }, '[5, 6]'),
    'str-typed-rev' => (sub { my $s = "{ my Int @a = 1, 2; @a.push(7); 1 }"; @a.=reverse; 1 }, '[40, 30]'),
    'str-push-md' => (sub { my $s = "{ my @a = 51; @a.push(3); 1 }"; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'str-md-none' => (sub { my $s = "{ my @a = 51; @a[2;0] = 1; 1 }"; 1 }, '[30, 40]'),
    'str-die-elem' => (sub { my $s = "{ my Int @a = 1, 2; @a[2;0] = 1; 1 }"; @a[0] = 3; 1 }, '[30, 40]'),
    'str-assign-start' => (sub { my $s = "{ my @a = 9; @a = 8, 7; @a[0]; 1 }"; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'str-plain-push' => (sub { my $s = "{ my @a = 5, 6; 1 }"; @a.push(4); 1 }, '[30, 40, 4]'),
    'nest-rev-start' => (sub { { do { my @a = 51, 52; @a.=reverse }; 1 }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'nest-bind-push' => (sub { { do { my @a := [5]; @a[1]++ }; 1 }; @a.push(4); 1 }, '[30, 40, 4]'),
    'nest-typed-asg' => (sub { { do { my Int @a = 1, 2; @a.push(7) }; 1 }; @a = 5, 6; 1 }, '[5, 6]'),
    'nest-push-rev' => (sub { { do { my @a = 51; @a.push(3) }; 1 }; @a.=reverse; 1 }, '[40, 30]'),
    'nest-md-md' => (sub { { do { my @a = 51; @a[2;0] = 1 }; 1 }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'nest-die-none' => (sub { { do { my Int @a = 1, 2; @a[2;0] = 1 }; 1 }; 1 }, '[30, 40]'),
    'nest-assign-elem' => (sub { { do { my @a = 9; @a = 8, 7; @a[0] }; 1 }; @a[0] = 3; 1 }, '[3, 40]'),
    'nest-plain-start' => (sub { { do { my @a = 5, 6; 1 }; 1 }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'given-rev-elem' => (sub { given 1 { my @a = 51, 52; @a.=reverse }; @a[0] = 3; 1 }, '[3, 40]'),
    'given-bind-start' => (sub { given 1 { my @a := [5]; @a[1]++ }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'given-typed-push' => (sub { given 1 { my Int @a = 1, 2; @a.push(7) }; @a.push(4); 1 }, '[30, 40, 4]'),
    'given-push-asg' => (sub { given 1 { my @a = 51; @a.push(3) }; @a = 5, 6; 1 }, '[5, 6]'),
    'given-md-rev' => (sub { given 1 { my @a = 51; @a[2;0] = 1 }; @a.=reverse; 1 }, '[40, 30]'),
    'given-die-md' => (sub { given 1 { my Int @a = 1, 2; @a[2;0] = 1 }; @a[2;0] = 1; 1 }, '[30, 40]'),
    'given-assign-none' => (sub { given 1 { my @a = 9; @a = 8, 7; @a[0] }; 1 }, '[30, 40]'),
    'given-plain-elem' => (sub { given 1 { my @a = 5, 6; 1 }; @a[0] = 3; 1 }, '[3, 40]'),
    'while-rev-none' => (sub { my $w = 0; while $w++ < 2 { my @a = 51, 52; @a.=reverse }; 1 }, '[30, 40]'),
    'while-bind-elem' => (sub { my $w = 0; while $w++ < 2 { my @a := [5]; @a[1]++ }; @a[0] = 3; 1 }, '[3, 40]'),
    'while-typed-start' => (sub { my $w = 0; while $w++ < 2 { my Int @a = 1, 2; @a.push(7) }; start { 1 }.result; @a[1]++; 1 }, '[30, 41]'),
    'while-push-push' => (sub { my $w = 0; while $w++ < 2 { my @a = 51; @a.push(3) }; @a.push(4); 1 }, '[30, 40, 4]'),
    'while-md-asg' => (sub { my $w = 0; while $w++ < 2 { my @a = 51; @a[2;0] = 1 }; @a = 5, 6; 1 }, '[5, 6]'),
    'while-die-rev' => (sub { my $w = 0; while $w++ < 2 { my Int @a = 1, 2; @a[2;0] = 1 }; @a.=reverse; 1 }, '[30, 40]'),
    'while-assign-md' => (sub { my $w = 0; while $w++ < 2 { my @a = 9; @a = 8, 7; @a[0] }; @a[2;0] = 1; 1 }, '[30, 40, [1]]'),
    'while-plain-none' => (sub { my $w = 0; while $w++ < 2 { my @a = 5, 6; 1 }; 1 }, '[30, 40]'),
;

my @module = module-subs;
for @cases.kv -> $i, (:key($name), :value($case)) {
    my ($sub, $expected) = $case.list;
    @a = 30, 40;
    try $sub();
    is @a.raku, $expected, "$name in the program";
    reset;
    @a = 1, 2;
    try @module[$i]();
    is state() ~ @a.raku, $expected ~ '[1, 2]', "$name in a module";
}

done-testing;
