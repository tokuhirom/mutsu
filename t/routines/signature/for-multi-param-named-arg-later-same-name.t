use v6;
use Test;

# A multi-parameter `for` loop's parameter passed as a named argument reaches
# the callee with its value, also when a later loop or a later `my` declares
# a variable of the same name in the same scope. The named argument read the
# later variable's unset slot, so `C.new(:value($name))` built `C` with `Any`
# (Alma's runtime, `for $pad.kv -> $name, $value { ... }`). Identical under
# raku.

plan 8;

class C { has $.value }
class T { has Str $.value }
sub named(:$value) { $value }

my %pad = u => 1;
for %pad.kv -> $name, $v {
    is C.new(:value($name)).value, "u", "colonpair named argument to .new";
    is C.new(value => $name).value, "u", "fat-arrow named argument to .new";
    is T.new(:value($name)).value, "u", "typed attribute";
    is named(:value($name)), "u", "named argument to a sub";
    my %h = value => $name;
    is C.new(|%h).value, "u", "flattened hash of the parameter";
}
for "w", 2 -> $name, $v {
    is C.new(:value($name)).value, "w", "a literal list source";
}
for <x> -> $name {
    is C.new(:value($name)).value, "x", "the later single-parameter loop";
}
my $name = "y";
is C.new(:value($name)).value, "y", "the later declaration itself";
