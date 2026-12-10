use Test;

# `substr-rw($v, ...) = x`, `subbuf-rw($v, ...) = x` and `undefine($v) = x`
# write into their first argument's container (ADR-19693 D1, stage 5): the VM
# binds `$v`'s own cell to the call, so the write reaches the variable in every
# frame shape without a by-name writeback. Expected values are rakudo 2026.11's.

plan 17;

my $s = "hello";
substr-rw($s, 0, 1) = "J";
is $s, 'Jello', 'substr-rw on a mainline variable';

sub in-sub { my $t = "abc"; substr-rw($t, 1, 1) = "XY"; $t }
is in-sub(), 'aXYc', 'substr-rw on a routine local';

my $o = "outer";
sub on-outer { substr-rw($o, 0, 2) = "OO" }
on-outer();
is $o, 'OOter', 'substr-rw on a variable the routine captured';

my $blk = { my $u = "xyz"; substr-rw($u, 2) = "!"; $u };
is $blk(), 'xy!', 'substr-rw in a block, no length';

my @a = "aa", "bb";
for @a -> $e is rw { substr-rw($e, 0, 1) = "Z" }
is @a.join(","), 'Za,Zb', 'substr-rw through an is rw loop parameter';

sub through-rw($p is rw) { substr-rw($p, 0, 1) = "Q" }
my $q = "qqq";
through-rw($q);
is $q, 'Qqq', 'substr-rw through an is rw parameter';

my $same1 = "same";
my $same2 = "same";
substr-rw($same2, 0, 1) = "T";
is "$same1 $same2", 'same Tame', 'only the named variable changes, not an equal one';

sub shadow {
    my $x = "outer";
    my $in = do { my $x = "inner"; substr-rw($x, 0, 1) = "I"; $x };
    "$in $x"
}
is shadow(), 'Inner outer', 'a shadowing inner variable is the one written';

my Str $typed = "typed";
substr-rw($typed, 0, 1) = "H";
is $typed, 'Hyped', 'substr-rw on a typed variable';

for 1..2 -> $n {
    my $l = "loop";
    substr-rw($l, 0, 1) = $n;
    is $l, "{$n}oop", "substr-rw in loop iteration $n";
}

my $ro := "ro";
throws-like { substr-rw($ro, 0, 1) = "X" }, Exception,
    'a variable bound to a value has no container to write';

my $b = Buf.new(1, 2, 3);
my $alias := $b;
subbuf-rw($b, 0, 1) = Buf.new(9, 9);
is $alias.list.join(","), '9,9,2,3', 'subbuf-rw splices the Buf every alias sees';

sub buf-local { my $bb = Buf.new(1, 2); subbuf-rw($bb, 1, 1) = Buf.new(7); $bb }
is buf-local().list.join(","), '1,7', 'subbuf-rw on a routine local';

{
    my $d = 5;
    undefine($d) = 7;
    is $d, 7, 'undefine as an lvalue assigns the variable';

    sub undef-local { my $z = 3; undefine($z) = 4; $z }
    is undef-local(), 4, 'undefine as an lvalue on a routine local';

    my Int $ti = 1;
    try { undefine($ti) = "str" }
    is $ti.raku, 'Int', 'a refused assignment leaves the variable undefined';
}
