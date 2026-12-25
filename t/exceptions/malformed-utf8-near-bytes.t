use Test;

# A malformed UTF-8 text is reported with the byte the decoder stopped at and
# the two before it (#23819).

plan 13;

for (0xff,)                    => '',
    (0xc0, 0x80)               => '',
    (97, 0xff)                 => ' near byte ff',
    (0xe3, 0x41, 0x42)         => ' near byte 41',
    (0xed, 0xa0, 0x80)         => ' near byte a0',
    (97, 98, 0xff)             => ' near bytes 62 ff',
    (97, 0xe3, 0x41)           => ' near bytes e3 41',
    (97, 98, 0xe3, 0x41, 98)   => ' near bytes 62 e3 41',
    (97, 98, 99, 100, 0xff, 9) => ' near bytes 63 64 ff',
    (97, 98, 0xf0, 0x9f, 0x41) => ' near bytes f0 9f 41' -> (:key(@bytes), :value($near)) {
    throws-like { Buf.new(@bytes).decode }, Exception, "@bytes.fmt('%02x')",
        message => /^ "Malformed UTF-8$near at line 1 col " \d+ $/;
}

throws-like { Buf.new(97, 10, 98, 0xff).decode }, Exception, 'the line is counted',
    message => 'Malformed UTF-8 near bytes 0a 62 ff at line 2 col 2';
throws-like { Buf.new(97, 0xe3, 0x81).decode }, Exception, 'a text that ends too early',
    message => 'Malformed termination of UTF-8 string';
is Buf.new(97, 0xe3, 0x81, 0x82).decode, 'aあ', 'a well-formed one';
