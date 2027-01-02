use MONKEY;
use Test;
# A List that reads its elements late behaves as a List before it has read them.

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { List.from-iterator(It.new(n => 3)) }; for 1 { c { V().push(3) }; c { V().unshift(3) }; c { V().pop }; c { V().shift }; c { V().STORE((1,2)) }; c { V().ASSIGN-POS(0, 2) } }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { List.from-iterator(It.new(n => 3)) }; say V().ACCEPTS((0,1,2)), V().ACCEPTS((0,1)), (0,1,2) ~~ V(), V() ~~ (0,1,2)｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { List.from-iterator(It.new(n => 3)) }; my $l = V(); my $s = $l.Seq; c { $s.sum }; c { $s.sum }; c { $l.sum }; my $t = $l.Seq; for $t<> { }; c { $t.map({ $_ }).List }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { List.from-iterator(It.new(n => 3)) }; my $l = V(); c { $l[0] = 4 }; $l = V(); c { $l[7] = 4 }; $l = V(); c { $l[0]:delete }; c { $l[0]++ }; say $l｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { Seq.new(It.new(n => 3)).List }; for 1 { c { V().push(3) }; c { V().unshift(3) }; c { V().pop }; c { V().shift }; c { V().STORE((1,2)) }; c { V().ASSIGN-POS(0, 2) } }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { Seq.new(It.new(n => 3)).List }; say V().ACCEPTS((0,1,2)), V().ACCEPTS((0,1)), (0,1,2) ~~ V(), V() ~~ (0,1,2)｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { Seq.new(It.new(n => 3)).List }; my $l = V(); my $s = $l.Seq; c { $s.sum }; c { $s.sum }; c { $l.sum }; my $t = $l.Seq; for $t<> { }; c { $t.map({ $_ }).List }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { Seq.new(It.new(n => 3)).List }; my $l = V(); c { $l[0] = 4 }; $l = V(); c { $l[7] = 4 }; $l = V(); c { $l[0]:delete }; c { $l[0]++ }; say $l｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (gather { take $_ for ^3 }).List }; for 1 { c { V().push(3) }; c { V().unshift(3) }; c { V().pop }; c { V().shift }; c { V().STORE((1,2)) }; c { V().ASSIGN-POS(0, 2) } }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (gather { take $_ for ^3 }).List }; say V().ACCEPTS((0,1,2)), V().ACCEPTS((0,1)), (0,1,2) ~~ V(), V() ~~ (0,1,2)｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (gather { take $_ for ^3 }).List }; my $l = V(); my $s = $l.Seq; c { $s.sum }; c { $s.sum }; c { $l.sum }; my $t = $l.Seq; for $t<> { }; c { $t.map({ $_ }).List }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (gather { take $_ for ^3 }).List }; my $l = V(); c { $l[0] = 4 }; $l = V(); c { $l[7] = 4 }; $l = V(); c { $l[0]:delete }; c { $l[0]++ }; say $l｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (^3).map({ $_ }).List }; for 1 { c { V().push(3) }; c { V().unshift(3) }; c { V().pop }; c { V().shift }; c { V().STORE((1,2)) }; c { V().ASSIGN-POS(0, 2) } }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (^3).map({ $_ }).List }; say V().ACCEPTS((0,1,2)), V().ACCEPTS((0,1)), (0,1,2) ~~ V(), V() ~~ (0,1,2)｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (^3).map({ $_ }).List }; my $l = V(); my $s = $l.Seq; c { $s.sum }; c { $s.sum }; c { $l.sum }; my $t = $l.Seq; for $t<> { }; c { $t.map({ $_ }).List }｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my sub V() { (^3).map({ $_ }).List }; my $l = V(); c { $l[0] = 4 }; $l = V(); c { $l[7] = 4 }; $l = V(); c { $l[0]:delete }; c { $l[0]++ }; say $l｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my $s = Seq.new(It.new(n => 3)); $s.cache; say $s.pairs, $s.kv, $s.List｣,
    Q｢my class It does Iterator { has $.n; has $!i = 0; method pull-one { $!i < $!n ?? $!i++ !! IterationEnd } }; my sub c(&c) { my $r = try c(); say $! ?? $!.^name ~ " " ~ $!.message.lines.head !! $r.raku }; my $s = Seq.new(It.new(n => 3)); my $w = $s.List.Seq; say "@$w[]"; my $v = List.from-iterator(It.new(n => 3)).Seq; say "@$v[1]"｣,
);
my @expected = (
    "X::Immutable Cannot call 'push' on an immutable 'List'\nX::Immutable Cannot call 'unshift' on an immutable 'List'\nX::Immutable Cannot call 'pop' on an immutable 'List'\nX::Immutable Cannot call 'shift' on an immutable 'List'\nX::Assignment::RO Cannot modify an immutable Int (0)\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\n",
    "TrueFalseTrueTrue\n",
    "3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n",
    "X::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::AdHoc Can not remove elements from a List\nX::Multi::NoMatch Cannot resolve caller postfix:<++>(Int:D); the following candidates\n(0 1 2)\n",
    "X::Immutable Cannot call 'push' on an immutable 'List'\nX::Immutable Cannot call 'unshift' on an immutable 'List'\nX::Immutable Cannot call 'pop' on an immutable 'List'\nX::Immutable Cannot call 'shift' on an immutable 'List'\nX::Assignment::RO Cannot modify an immutable Int (0)\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\n",
    "TrueFalseTrueTrue\n",
    "3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n",
    "X::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::AdHoc Can not remove elements from a List\nX::Multi::NoMatch Cannot resolve caller postfix:<++>(Int:D); the following candidates\n(0 1 2)\n",
    "X::Immutable Cannot call 'push' on an immutable 'List'\nX::Immutable Cannot call 'unshift' on an immutable 'List'\nX::Immutable Cannot call 'pop' on an immutable 'List'\nX::Immutable Cannot call 'shift' on an immutable 'List'\nX::Assignment::RO Cannot modify an immutable Int (0)\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\n",
    "TrueFalseTrueTrue\n",
    "3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n",
    "X::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::AdHoc Can not remove elements from a List\nX::Multi::NoMatch Cannot resolve caller postfix:<++>(Int:D); the following candidates\n(0 1 2)\n",
    "X::Immutable Cannot call 'push' on an immutable 'List'\nX::Immutable Cannot call 'unshift' on an immutable 'List'\nX::Immutable Cannot call 'pop' on an immutable 'List'\nX::Immutable Cannot call 'shift' on an immutable 'List'\nX::Assignment::RO Cannot modify an immutable Int (0)\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\n",
    "TrueFalseTrueTrue\n",
    "3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n3\nX::Seq::Consumed The iterator of this Seq is already in use/consumed by another Seq (you\n",
    "X::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::Assignment::RO Cannot modify an immutable List ((0 1 2))\nX::AdHoc Can not remove elements from a List\nX::Multi::NoMatch Cannot resolve caller postfix:<++>(Int:D); the following candidates\n(0 1 2)\n",
    "(0 => 0 1 => 1 2 => 2)(0 0 1 1 2 2)(0 1 2)\n",
    "0 1 2\n1\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
