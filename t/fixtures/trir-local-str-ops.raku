use nqp;

# Fixture for t/vm/codegen/adr8673-trir-local-str-ops.t: `nqp::eqat` and
# `nqp::index` with a literal needle, `nqp::substr` and `nqp::findcclass` /
# `nqp::findnotcclass`, all over a plain `str` parameter, so TRIR reads the
# string slot and the needle in place. Each call is made twice (a TRIR bug
# gives a right first answer and a wrong later one).

sub eq-at(str $t, int $p) { nqp::eqat($t, '"', $p) ~ nqp::eqat($t, 'ab', $p) }
sub find-q(str $t, int $from) { nqp::index($t, '"', $from) }
sub cut(str $t, int $from, int $want) { nqp::substr($t, $from, $want) }
sub word-end(str $t, int $p) {
    nqp::findnotcclass(nqp::const::CCLASS_WORD, $t, $p, nqp::sub_i(nqp::chars($t), $p))
}
sub digit-at(str $t, int $p) {
    nqp::findcclass(nqp::const::CCLASS_NUMERIC, $t, $p, nqp::sub_i(nqp::chars($t), $p))
}

# The int operand rebinds the string: the generic form must be kept, which
# reads the string before the operand runs.
sub rebinds(str $t) {
    my str $s = $t;
    nqp::eqat($s, 'b', nqp::stmts(($s = 'xb'), 0)) ~ $s
}

# Inlined into its caller: the needle constant is renumbered into the
# caller's constant table.
sub starts-q(str $t) { nqp::eqat($t, '"', 0) ~ nqp::index($t, ':', 0) }
sub use-starts-q(str $t) { starts-q($t) }

for ^2 {
    say 'eqat => ', (eq-at('x"ab', 1), eq-at('x"ab', 2), eq-at('x"ab', 9), eq-at("é\"ab", 1)).join(' ');
    say 'index => ', (find-q('ab"cd"', 0), find-q('ab"cd"', 3), find-q('abcd', 0),
        find-q("é\"x", 0), find-q('ab"', 7)).join(' ');
    say 'substr => ', (cut('lib/Mod/N1', 4, 3), cut('abc', 1, 99), cut('abc', -2, 1),
        cut('héllo', 1, 3), cut('abc', 3, 1)).raku;
    say 'cclass => ', (word-end('Mod::N1', 0), word-end('abc', 0), word-end('a-b', 2),
        digit-at('ab12', 0), digit-at('abc', 0)).join(' ');
    say 'rebinds => ', rebinds('ab');
    say 'inlined => ', use-starts-q('"k":1'), ' ', use-starts-q('k');
}
