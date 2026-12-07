use Test;

plan 11;

# A named subrule's embedded code belongs to the rule's defining package,
# even when a regex literal and its caller each belong to other packages.
grammar G {
    token named { <{ $?PACKAGE.^name }> }
    token nested { <named> }
    token asserted { 'G' <?{ $?PACKAGE.^name eq 'G' }> }
}

grammar Base {
    token named { <{ $?PACKAGE.^name }> }
}
grammar Child is Base {
    token TOP { <named> }
}

grammar VirtualBase {
    token named { <sub> <{ $?PACKAGE.^name }> }
    token sub { B }
}
grammar VirtualChild is VirtualBase {
    token sub { C }
    token TOP { <named> }
}

package H {
    our $direct = rx/<G::named>/;
    our $nested = rx/<G::nested>/;
    our $after = rx/<G::named> <{ $?PACKAGE.^name }> /;
    our $within = rx/x <G::named> y/;
    our $asserted = rx/x <G::asserted> y/;
    our $inherited = rx/<Child::named>/;
}

package I {
    ok 'G' ~~ $H::direct, 'named subrule sees its defining package';
    nok 'H' ~~ $H::direct, 'the regex literal does not replace the rule package';
    nok 'I' ~~ $H::direct, 'the matching caller does not replace the rule package';
    ok 'G' ~~ $H::nested, 'a nested named subrule keeps its defining package';
    nok 'I' ~~ $H::nested, 'nested subrule ignores the caller package';
    ok 'GH' ~~ $H::after, 'the outer regex regains its own package after the rule';
    ok 'xGy' ~~ $H::within, 'a subrule in a larger regex sees its own package';
    ok 'xGy' ~~ $H::asserted, 'a named rule assertion sees its own package';
    ok 'Base' ~~ $H::inherited, 'an inherited rule sees its declaration package';
    ok Child.parse('Base'), 'an inherited nested call keeps declaration package';
    ok VirtualChild.parse('CVirtualBase'),
        'inherited code is lexical while its nested rule dispatch stays virtual';
}
