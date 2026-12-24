use Test;

# The property tables are those of Unicode 18, as in Rakudo 2026.11 (#23512).

plan 24;

is 0x3D000.uniprop, 'Lo', 'a seal character is a letter';
is 0x3D000.uniprop('Script'), 'Seal', '... of its script';
is 0x3D000.uniprop('Block'), 'Seal', '... and block';
is 0x3D000.uniprop('Age'), '18.0', '... and age';
is 0x3D000.uniname, 'SMALL SEAL CHARACTER-3D000', '... and name';
ok "\x[3D000]" ~~ /^ \w $/, '... and matches \w';

is 0x18E00.uniname, 'JURCHEN CHARACTER-18E00', 'a computed name';
is 0x18D20.uniname, 'TANGUT IDEOGRAPH-18D20', 'the longer Tangut supplement';
is 0x2B81E.uniname, 'CJK UNIFIED IDEOGRAPH-2B81E', 'the new CJK ideograph';
is 0x2B81F.uniprop, 'Cn', 'the codepoint after it is unassigned';

is 0x1FADD.uniname, 'PICKLE', 'a stored name';
is "\c[PICKLE]".ord, 0x1FADD, '... in a string';
is uniparse('jurchen radical-01').ord, 0x191A0, 'a name in lower case';
is 0x20C2.uniprop, 'Sc', 'a currency sign';
is 0x1D250.uniprop('Block'), 'Musical Symbols Supplement', 'a new block';
is 0x125A8.uniprop('Script'), 'Proto_Cuneiform', 'a new script';
is "\x[12475]".unival, 8, 'the value of a new number';
is 0x10FFFF.uniprop('Age'), 'Unassigned', 'the last noncharacter has no age';

is 0x2B81F.uniname, '<reserved-2B81F>', 'an unassigned codepoint between two CJK blocks has no name';
is "\x[32403]".unival, 200, 'the value of an ideograph';
is 0xD800.uniprop('Script'), 'Unknown', 'the script of a surrogate';
is 0xD800.uniprop('Age'), '2.0', '... its age';
is 0xD800.uniprop('Bidi_Class'), 'L', '... another property';
is 0xD800.uniprop('Alphabetic'), False, '... and a binary one';
