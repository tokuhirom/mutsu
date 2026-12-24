use Test;

# `unimatch` with a property knows every name of its values, and without one
# the names that ask about the codepoint as a whole (#23512).

plan 20;

ok "A".unimatch("Latin", "Script"), 'the long name of a Script';
ok "A".unimatch("Latn", "sc"), 'the short one';
nok "α".unimatch("Latn", "sc"), '... of another character';
ok "A".unimatch("Uppercase_Letter", "gc"), 'the long name of a General_Category';
ok "A".unimatch("Lu", "General_Category"), 'the short one';
ok "א".unimatch("Right_To_Left", "bc"), 'a Bidi_Class';
ok "א".unimatch("R", "Bidi_Class"), 'the short one';
ok "A".unimatch("Alphabetic", "Line_Break"), 'a Line_Break';
ok 0x301.unimatch("Above", "ccc"), 'a Canonical_Combining_Class by name';
ok 0x301.unimatch("230", "ccc"), '... and by number';
nok 0x301.unimatch("0", "ccc"), '... another number';
ok "1".unimatch("De", "nt"), 'a Numeric_Type';

is-deeply (0x41, 0x378, 0xD800, 0x10FFFF).map(*.unimatch("Assigned")).List,
    (True, False, True, False), 'Assigned';
is-deeply (0x41, 0x378, 0xD800, 0xE000).map(*.unimatch("Any")).List,
    (True, False, True, True), 'Any';
is-deeply (0x31, 0xB2, 0xBD).map(*.unimatch("Decimal")).List, (True, False, False), 'Decimal';
is-deeply (0x31, 0xB2, 0xBD).map(*.unimatch("Digit")).List, (False, True, False), 'Digit';
is-deeply (0x31, 0xB2).map(*.uniprop("Decimal")).List, <Decimal Digit>, 'uniprop of a value of Numeric_Type';
is 0x41.uniprop("Assigned"), 1, 'uniprop Assigned';
ok "A".unimatch("ASCII"), 'ASCII is a name of Basic Latin';
nok "é".unimatch("ASCII"), '... which ends before U+0080';
