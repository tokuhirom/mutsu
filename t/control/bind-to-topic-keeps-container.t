use Test;

# #20061: `$x := $_` binds the container `$_` holds at that moment, not the
# name `$_`. A block's topic is rebound and restored around the block, so a
# name alias read afterwards saw the outer topic (MoarVM::Bytecode's
# `if ... -> $_ { $annotation := $_ }` then blessed `Any` into a `str`).
plan 5;

sub after-if($v) {
    my $a := "";
    if $v -> $_ { $a := $_ }
    $_ = 5;
    $a
}
is after-if("jump"), "jump", 'a pointy if topic stays bound after the block';

sub after-map {
    my $a := "";
    if "jump" -> $_ { $a := $_ }
    my @x = (1, 2).map: { .succ };
    $a
}
is after-map(), "jump", 'and after a map rebinds $_ inside';

class C {
    has str $.a;
    method make($head) {
        my $annotation := "";
        if $head.starts-with(".") && $head.substr(1) -> $_ { $annotation := $_ }
        my @info = <a b>.grep(*.starts-with("a"));
        self.bless(:a($annotation))
    }
}
is C.make(".j").a, "j", 'a native str attribute takes the bound value';

my @arr = 1, 2, 3;
for @arr { my $x := $_; $x = 9 if $x == 2 }
is @arr, [1, 9, 3], 'a for topic still binds the element container';

given my $g = 5 { my $y := $_; $y = 7 }
is $g, 7, 'and a given topic the variable';
