# The Age, Block and emoji short-name tables are stored without per-entry
# `&str` pointers (#19798); these pin their answers to rakudo's.
use Test;
use nqp;

plan 6;

is (0x41, 0x1F6, 0x20C0, 0x1FAE9, 0x10FFFF, 0xE0001).map({ .uniprop('Age') }).join(','),
    '1.1,3.0,14.0,16.0,Unassigned,3.1', 'Age of codepoints across the table';
is (0x41, 0x100, 0x3042, 0x1F600, 0x10FFFF).map({ .uniprop('Block') }).join(','),
    'Basic Latin,Latin Extended-A,Hiragana,Emoticons,Supplementary Private Use Area-B',
    'Block names, first to last';
is 0x378.uniprop('Block'), 'Greek and Coptic', 'an unassigned codepoint answers its block';
is "\c[grinning face]\c[family: man woman girl boy]".ords.elems, 8, 'emoji short names, including a ZWJ sequence';
is "\c[abacus]".ord, 129518, 'another emoji short name';
is nqp::unipvalcode(nqp::unipropcode('Block'), 'Latin1Sup'), 2, 'a Block value alias';
