use Test;

# The names `uniprop`, `uniprops` and `unimatch` know, and what they answer
# for a name that is a property's value (#23512).

plan 17;

is-deeply <age sc gc blk WSpace wspace pat_ws Pat_WS>.map({ 0x20.uniprop($_) }).List,
    ('1.1', 'Common', 'Zs', 'Basic Latin', True, True, True, True), 'short names';
is-deeply <AGE GC Nv NV Blk>.map({ 0x20.uniprop($_) }).List, (0, 0, 0, 0, 0),
    'a short name has its own case';
is-deeply <EMod EBase EComp ExtPict EPres RI>.map({ 0x1F466.uniprop($_) }).List,
    (False, True, False, True, True, False), 'the emoji names';
is 0x41.uniprop('Foo'), 0, 'an unknown name answers 0';
is-deeply <Lu Nd W Na>.map({ 0x3042.uniprop($_) }).List, ('Lo', 'Lo', 'W', 'W'),
    'a value names its property';

ok 0x375.unimatch('Greek'), 'a script';
ok 0x41.unimatch('Basic_Latin'), 'a block';
ok 0x954.unimatch('Inherited'), 'the script Inherited';
nok 0x954.unimatch('Devanagari'), 'a name that is a script and a block is the script';
ok 0x41.unimatch('LC'), 'a group of general categories';

is 'ab'.uniprops('Script').^name, 'Seq', 'uniprops is a Seq';

# Case mappings are normalized.
is 0x1F8C.uniprop('Lowercase_Mapping'), "\x[1F84]", 'a lowercase mapping';
is 0xDF.uniprop('uc'), 'SS', 'an uppercase mapping of two letters';

# Numbers.
is "\x[2189]".unival, 0, 'the fraction 0/3 is 0';
isa-ok "\x[2189]".unival, Int, '... an Int';
is '京'.unival, 10_000_000_000_000_000, 'a large CJK number';
is-deeply "\x[BD]".unival, 0.5, 'a fraction';
