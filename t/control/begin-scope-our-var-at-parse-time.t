use v6;
use Test;

# ADR-20414 B1 (#20166): an `our` variable that a block, a routine or a
# package body declares is a lexical alias of its package's stash entry. A
# BEGIN after the declaration reaches that entry and runs when the parse
# reaches it. The declaration adopts what the BEGIN left there when it runs,
# unless it has an initializer of its own. Every expectation is what rakudo
# prints.

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('{ our $t; BEGIN say "parse " ~ $t.raku }; 1 +;'), "parse Any\n",
    'a BEGIN that reads a block `our` scalar runs at parse time';
is run-code('{ our @a; BEGIN say "parse " ~ @a.raku }; 1 +;'), "parse []\n",
    'it sees an `our` array as an empty Array';
is run-code('module M { our %h; BEGIN say "parse " ~ %h.raku }; 1 +;'), "parse \{}\n",
    'and a package body `our` hash as an empty Hash';

{
    our %Store;
    BEGIN %Store = (a => 1);
    is %Store<a>, 1, 'a BEGIN write to a block `our` hash survives the declaration';
}

{
    our $Scalar;
    BEGIN $Scalar = 5;
    is $Scalar, 5, 'so does one to a scalar named like a type';
}
is $GLOBAL::Scalar, 5, 'the block `our` is the GLOBAL stash entry';

{
    our @List;
    BEGIN @List.push(1);
    BEGIN @List.push(2);
    is @List, [1, 2], 'a later BEGIN starts from what an earlier one left';
}

module M1 { our @T; BEGIN @T = (7, 8); our sub count { @T.elems } }
is @M1::T, [7, 8], 'a package body `our` is the package stash entry';
is M1::count(), 2, 'the package routine reads the same array';

sub counter { our $calls; BEGIN $calls = 10; ++$calls }
counter();
is counter(), 12, 'a routine `our` starts from what the BEGIN stored';

{
    our $init = 4;
    my $seen;
    BEGIN $seen = $init.raku;
    is "$seen $init", 'Any 4', 'an initializer runs later and replaces it';
}

# vim: expandtab shiftwidth=4
