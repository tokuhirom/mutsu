use Test;

# The binary properties, Word_Break, Sentence_Break and the case mappings are of
# the same Unicode version as General_Category: a character that Unicode 17 or 18
# added has them too (#23947).

plan 18;

is-deeply <Alphabetic ID_Continue Grapheme_Extend Case_Ignorable>.map({ 0x05C8.uniprop($_) }).List,
    (True, True, True, True), 'a Hebrew mark of Unicode 18';
is-deeply <Alphabetic Lowercase Math ID_Start Uppercase>.map({ 120486.uniprop($_) }).List,
    (True, True, True, True, False), 'a mathematical letter of Unicode 18';
is-deeply (0x295.uniprop, 0x295.uniprop('Lowercase')), ('Lo', False),
    'a letter that is no longer lowercase';

subtest 'a regex asks the same properties' => {
    plan 6;
    my $mark = 0x05C8.chr;
    ok $mark ~~ /^ <:Mn> $/, 'by category';
    ok $mark ~~ /^ <:Alphabetic> $/, 'by a binary property';
    ok $mark ~~ /^ <:Script<Hebrew>> $/, 'by script';
    ok 120486.chr ~~ /^ <:Ll> $/, 'a letter by category';
    ok 120486.chr ~~ /^ <:L> $/, 'a letter by the group of categories';
    nok 0x295.chr ~~ /<:Ll>/, 'U+0295 is not Ll';
}

ok "A" ~~ /<:Upper>/ && "a" !~~ /<:Upper>/, 'a property by its short name in a regex';
ok "漢" ~~ /<:Hani>/ && "a" ~~ /<:latin>/, 'a script by its other names in a regex';
nok "A" ~~ /<:isLu>/, 'a name with "is" in front is no category';

# Every letter and mark is what the derivation of the property says.
is (0x80 .. 0x1FFFF).grep({ .uniprop.starts-with('L') && !.uniprop('Alphabetic') }).elems, 0,
    'every letter is Alphabetic';

nok 0x2065.uniprop('Default_Ignorable_Code_Point'), 'an unassigned codepoint has no property';
ok 0xFDD0.uniprop('Noncharacter_Code_Point'), '... but a noncharacter is one';

is-deeply (0x1F1E6, 0x20, 0x66B, 0x5F3, 0xAA80).map(*.uniprop('Word_Break')).List,
    <Regional_Indicator WSegSpace Numeric ALetter Other>, 'Word_Break';
is-deeply (0x3B, 0xFE52, 0x600, 0x10D0, 0x275B).map(*.uniprop('Sentence_Break')).List,
    <SContinue ATerm Numeric OLetter Close>, 'Sentence_Break';

is-deeply (0x1C89, 0xA7CB, 0x2C2F, 0x10570).map(*.chr.fc.ord).List,
    (0x1C8A, 0x264, 0x2C5F, 0x10597), 'the case folding of capitals added since Unicode 14';
is-deeply ("\x[10D0]".tc, "\x[10D0]".tclc, "\x[10D0]".uc).map(*.ord).List,
    (0x10D0, 0x10D0, 0x1C90), 'a Georgian letter is its own titlecase';

ok "1" ~~ /<:digit>/ && "\t" ~~ /<:cntrl>/ && "a" ~~ /<:ascii>/, 'the POSIX names in a regex';
ok "Ā" ~~ /<:Latin_Ext_A>/, 'a block by its short name';
ok 0xFDD0.chr ~~ /<:C>/ && 0xFDD0.chr ~~ /<:Any>/ && 0x378.chr !~~ /<:C>/,
    'a noncharacter is assigned';
ok "a" ~~ /<:gc<Letter>>/ && "1".unimatch('Numeric') && !"½".unimatch('Numeric'),
    'a group of categories, and Numeric as a Sentence_Break value';
