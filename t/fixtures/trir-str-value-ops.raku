use nqp;

# Fixture for t/vm/codegen/adr0112-trir-str-value-ops.t: `nqp::index`,
# `nqp::strtocodes`, `nqp::strfromcodes` and `nqp::p6scalarwithvalue` in
# routines TRIR accepts, so they run its typed forms. Each call is made
# twice (a TRIR bug gives a right first answer and a wrong later one).

sub find(str $hay, $needle, int $from) {
    nqp::index($hay, $needle, $from)
}

# JSON::Fast's `parse-string-slow` shape: decompose a slice into a fresh
# `NFD`, then build the string back from its codepoints.
sub round-trip(str $text, int $start, int $end) {
    my $codes := nqp::strtocodes(
      nqp::substr($text, $start, $end - $start),
      nqp::const::NORMALIZE_NFD,
      nqp::create(NFD)
    );
    nqp::elems($codes) ~ ':' ~ nqp::strfromcodes($codes)
}

# A target that is refilled, not appended to.
sub refill(str $a, str $b) {
    my $buf := nqp::create(NFC);
    nqp::strtocodes($a, nqp::const::NORMALIZE_NFC, $buf);
    my int $first = nqp::elems($buf);
    nqp::strtocodes($b, nqp::const::NORMALIZE_NFC, $buf);
    $first ~ '/' ~ nqp::elems($buf)
}

# JSON::Fast's `parse-obj` shape: bind each value into a Hash's storage
# through `p6scalarwithvalue`.
sub build-hash($a, $b, $c) {
    my %result;
    my $hash := nqp::ifnull(
      nqp::getattr(%result, Map, '$!storage'),
      nqp::bindattr(%result, Map, '$!storage', nqp::hash)
    );
    my $descriptor := nqp::getattr(%result, Hash, '$!descriptor');
    nqp::bindkey($hash, 'a', nqp::p6scalarwithvalue($descriptor, $a));
    nqp::bindkey($hash, 'b', nqp::p6scalarwithvalue($descriptor, $b));
    nqp::bindkey($hash, 'c', nqp::p6scalarwithvalue($descriptor, $c));
    %result
}

for ^2 {
    say 'index => ', (
        find('lib/Mod/N1.rakumod', '"', 0),
        find('ab"cd"', '"', 0),
        find('ab"cd"', '"', 3),
        find('ab"cd"', '"', 9),
        find('ab"cd"', '"', -1),
        find('ñandú"x', '"', 1),
        find('a12b12', '12', 2),
    ).join(' ');
    say 'round-trip => ', round-trip('"lib/Mod/N1.rakumod"', 1, 19), ' ',
        round-trip('xx"élan"', 3, 7), ' ', round-trip('', 0, 0);
    say 'refill => ', refill('abcdef', 'xy');
    my %h = build-hash(True, [1, 2], 'x');
    say 'hash => ', %h<a>.raku, ' ', %h<b>.raku, ' ', %h<c>.raku, ' ', +%h<b>.list, ' ', %h.keys.sort.join(',');
}
