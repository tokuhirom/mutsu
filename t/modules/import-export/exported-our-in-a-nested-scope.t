use lib 't/lib';
use Test;

# A module's exported `our` variable, imported in a block, a routine or an
# EVAL, is one container for the module and the importer (#25995).

plan 24;

class A { use ExportedOurUnit; method m { st("ab"); @list = |@list, 4; sh } }
is-deeply A.m, ["a", "b", 4], 'imported in a class body';

{
    use ExportedOurBare;
    fill("abc");
    is $field, "abc", 'a block sees what the routine of a file without a package stored';
    $field = 5;
    is rd, 5, '... and the routine what the block stored';
    sta("ab");
    is-deeply @arr, ["a", "b"], 'the same for an array';
    @arr = 5, 6;
    is-deeply sha, [5, 6], '... and back';
    @arr.push(7);
    is-deeply sha, [5, 6, 7], '... also after a push';
}

sub g {
    use ExportedOurBare;
    fill("abd");
    my $first = $field;
    $field = 4;
    sta("xy");
    my @seen = @arr;
    @arr = 1;
    ($first, rd, @seen.join, sha.elems)
}
is-deeply g, ("abd", 4, "xy", 1), 'imported in a routine';
is-deeply g, ("abd", 4, "xy", 1), '... called again';
is-deeply EVAL('use ExportedOurBare; fill("q"); my $a = $field; $field = 3; ($a, rd)'),
    ("q", 3), 'imported in an EVAL';

{
    use ExportedOurUnit;
    st("ab");
    is-deeply @list, ["a", "b"], 'an array of a unit module';
    @list = 5, 6;
    is-deeply sh, [5, 6], '... and back';
    sth("ab");
    is-deeply %h, { ab => 1 }, 'a hash';
    %h = :5k;
    is-deeply shh, { k => 5 }, '... and back';
    %h<u> = 4;
    is-deeply shh, { k => 5, u => 4 }, '... also an element';
    my &c = { @list = 7, 8 };
    c();
    is-deeply sh, [7, 8], 'assigned in a closure of the block';
    is-deeply @ExportedOurUnit::list, [7, 8], '... and read by its full name';
    my $r := @list;
    st("yz");
    is-deeply $r, ["y", "z"], 'a variable bound to it';
    put-value("s");
    is $value, "s", 'a scalar';
}

sub h {
    use ExportedOurUnit;
    st("ab");
    my @seen = @list;
    @list = 5, 6;
    (@seen.join, sh.join)
}
is-deeply h, ("ab", "56"), 'imported in a routine';
is-deeply h, ("ab", "56"), '... called again';

is-deeply EVAL('use ExportedOurUnit; st("ab"); my $a = @list.join; @list = 5, 6; ($a, sh.join)'),
    ("ab", "56"), 'imported in an EVAL';

if 1 { use ExportedOurUnit; @list = 1, 2; is-deeply sh, [1, 2], 'one block' }
if 1 {
    use ExportedOurUnit;
    is-deeply @list, [1, 2], '... and another see the same array';
    st("zz");
    is-deeply @list, ["z", "z"], '... after a store in the module too';
}
