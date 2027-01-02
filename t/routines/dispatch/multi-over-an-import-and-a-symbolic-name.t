use lib $?FILE.IO.parent(3).child("lib");
use Test;
use PlainSubOverMulti;

# `::("&over")` looks the routine up in the scopes around the place it is
# written in: an imported `over` is hidden by a `multi over` there, and not by
# one of a caller.

plan 19;

sub elsewhere { ::("&over")(1) }
sub elsewhere-too { &::("over")(1) }
class C { method m { ::("&over")(1) } }
my $closure = { ::("&over")(1) };

my &block = {
    multi over($x) { "own$x" }
    is elsewhere(), "imported1", "a routine called from a closure that declares a multi";
    is elsewhere-too(), "imported1", '&::("over") there';
    is C.m, "imported1", "a method";
    is $closure(), "imported1", "a closure";
    is ::("&over")(2), "own2", "the closure itself sees its multi";
    is &::("over")(2), "own2", '&::("over") too';
    is &over(2), "own2", "and &over";
    is EVAL('over(3)'), "own3", "and a call in an EVAL";
    is EVAL('::("&over")(3)'), "own3", "and the symbolic name in an EVAL";
    my $inner = { ::("&over")(4) };
    is $inner(), "own4", "and a closure inside";
    is EVAL('elsewhere()'), "imported1", "a routine called from an EVAL there";
};
block();

(1,).map({ multi over($x) { "own$x" }; is elsewhere(), "imported1", "from a block of .map" }).eager;

sub routine {
    multi over($x) { "own$x" }
    my sub nested { ::("&over")(6) }
    is elsewhere(), "imported1", "from a routine that declares a multi";
    is nested(), "own6", "a routine inside sees the multi";
    is (1,).map({ ::("&over")(7) }).head, "own7", "and so does a block";
}
routine();

for 1, 2 {
    multi over($x) { "own$x" }
    is ::("&over")($_), "own$_", "a loop body that declares a multi";
    EVAL("over(1)");
}
is ::("&over")(3), "imported3", "after the loop the import is in sight again";
is &over(3), "imported3", "for &over too";
