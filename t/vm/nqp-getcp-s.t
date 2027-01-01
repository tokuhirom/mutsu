use nqp;
use Test;

# `nqp::getcp_s` answers a codepoint, or a negative number of its own for a
# grapheme of several codepoints (Selkie's width scanner).
plan 11;

is nqp::getcp_s("aé─", 2), 0x2500, 'the codepoint at a position';
is nqp::getcp_s("ab", 0), 97, '... of an ASCII string';
is nqp::getcp_s("e\x[301]x", 0), 0xE9, 'a grapheme that composes is its codepoint';
ok nqp::getcp_s("e\x[323]\x[302]\x[301]x", 0) < 0, 'one that does not is a negative number';
ok nqp::getcp_s("\r\nx", 0) < 0, '... and so is a CR LF pair';
is nqp::getcp_s("\r\nx", 0), nqp::getcp_s("ab\r\n", 2), 'the same number wherever the grapheme is';
isnt nqp::getcp_s("\r\n", 0), nqp::getcp_s("\x[1F1EF]\x[1F1F5]", 0), 'another one for another grapheme';
my int $cp = nqp::getcp_s("xyz", 1);
is $cp, 121, 'the answer is a native int';
throws-like { nqp::getcp_s("ab", 5) }, Exception, message => /'Invalid string index: max 1, got 5'/,
    'a position past the end is refused';
throws-like { nqp::getcp_s("ab", -1) }, Exception, message => /'Invalid string index: max 1, got -1'/,
    '... and a negative one';
throws-like { nqp::getcp_s(nqp::null_s, 0) }, Exception, message => /'requires a concrete string'/,
    '... and a null string';
