use lib $?FILE.IO.parent(3).child("lib");
use Test;
use PlainSubOverMulti;

# What `over` names at run time (`::("&over")`, an `EVAL`) in a scope that
# declares a `multi over`: an imported plain routine is hidden, and an
# imported family has the scope's candidates too.

plan 14;

sub with-proto {
    proto over(|) {*}
    multi over($x) { "own$x" }
    my &closure = { EVAL("over(6)") };
    is closure(), "own6", "an EVAL in a closure beside a proto and its multi";
    my &symbolic = { EVAL('::("&over")(7)') };
    is symbolic(), "own7", "a symbolic name in that EVAL";
    is (1,).map({ EVAL("over(8)") }).head, "own8", "an EVAL in a block of .map";
    is EVAL("over(9)"), "own9", "an EVAL in the routine itself";
}
with-proto();

{
    proto over(|) {*}
    multi over($x) { "own$x" }
    my &closure = { EVAL("over(6)") };
    is closure(), "own6", "in a block of the program";
}

{
    { use PlainSubOverMulti; }
    multi over($x) { "own$x" }
    is (1,).map({ ::("&over")(5) }).head, "own5", "behind a block that imports it once more";
}

sub with-family {
    use ImportedIntFamily;
    {
        multi over($x) { "own$x" }
        is (1,).map({ ::("&over")(2) }).head, "family2", "the narrower imported candidate";
        is ::("&over")(2), "family2", "in the block itself";
        is ::("&over")(1.5), "own1.5", "the block's candidate for another type";
        is EVAL("over(3)"), "family3", "an EVAL: the imported candidate";
        is EVAL("over(3.5)"), "own3.5", "an EVAL: the block's candidate";
        { is ::("&over")(4), "family4", "in a block inside" }
    }
    {
        proto over(|) {*}
        multi over($x) { "own$x" }
        is ::("&over")(2), "own2", "a proto opens a family of its own";
        is EVAL("over(2)"), "own2", "for an EVAL too";
    }
}
with-family();
