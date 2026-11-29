use nqp;

# Fixture for t/vm/codegen/adr0112-trir-cclass-ops.t: `nqp::findcclass`,
# `nqp::findnotcclass` and `nqp::iscclass` in routines TRIR accepts, so they
# run its typed forms. Each call is made twice (a TRIR bug gives a right
# first answer and a wrong later one).

# JSON::Fast's `parse-string` / `parse-numeric` shape: scan a window from a
# position, the count computed from the string's length.
sub find-not(int $class, str $text, int $pos) {
    nqp::findnotcclass($class, $text, $pos, nqp::sub_i(nqp::chars($text), $pos))
}

sub find(int $class, str $text, int $pos, int $count) {
    nqp::findcclass($class, $text, $pos, $count)
}

sub is-class(int $class, str $text, int $pos) {
    nqp::iscclass($class, $text, $pos)
}

# A routine-local string and the constants as `nqp::const::` operands.
sub word-end(str $text) {
    my int $end = nqp::findnotcclass(nqp::const::CCLASS_WORD, $text, 0, nqp::chars($text));
    my int $digit = nqp::iscclass(nqp::const::CCLASS_NUMERIC, $text, $end);
    $end ~ '/' ~ $digit
}

for ^2 {
    say 'find-not => ', (
        find-not(nqp::const::CCLASS_WORD, 'abc_9/x', 0),
        find-not(nqp::const::CCLASS_WORD, 'abc', 0),
        find-not(nqp::const::CCLASS_NUMERIC, '12.5e3', 3),
        find-not(nqp::const::CCLASS_WORD, 'ñandú x', 0),
        find-not(nqp::const::CCLASS_WORD, 'abc', 7),
        find-not(nqp::const::CCLASS_WHITESPACE, "  \t\nz", 1),
    ).join(' ');
    say 'find => ', (
        find(nqp::const::CCLASS_NUMERIC, 'abc123', 0, 6),
        find(nqp::const::CCLASS_NUMERIC, 'abc123', 0, 2),
        find(nqp::const::CCLASS_UPPERCASE, 'abcDef', 1, 100),
        find(nqp::const::CCLASS_NUMERIC, 'abc', -3, 2),
        find(nqp::const::CCLASS_NUMERIC, 'ab1', -1, 5),
        find(nqp::const::CCLASS_NUMERIC, 'ab1', 1, -2),
        find(nqp::const::CCLASS_NUMERIC, '', 0, 3),
    ).join(' ');
    say 'is-class => ', (
        is-class(nqp::const::CCLASS_NUMERIC, 'a1', 1),
        is-class(nqp::const::CCLASS_NUMERIC, 'a1', 0),
        is-class(nqp::const::CCLASS_ALPHABETIC, 'é1', 0),
        is-class(nqp::const::CCLASS_NUMERIC, 'a1', 5),
        is-class(nqp::const::CCLASS_NUMERIC, 'a1', -1),
    ).join(' ');
    say 'word-end => ', word-end('key9:value'), ' ', word-end('abc'), ' ', word-end('ab 1');
}
