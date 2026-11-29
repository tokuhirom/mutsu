use Test;
use nqp;

# A `Uni:D` / `NFD:D` parameter checks a codepoint store by its own core type
# (#8673: the core form names skip the type-table lookups, the answer is the
# same). Each call is made twice: a routine runs on a faster tier from its
# second call on.

plan 10;

sub take-uni(Uni:D \c) { c.^name ~ ':' ~ nqp::elems(c) }
sub take-nfd(NFD:D \c) { c.^name }
sub take-nfc(NFC:D $c) { $c.^name }

for ^2 -> $round {
    is (take-uni("hé".NFD), take-uni("hé".NFC), take-uni(Uni.new(104, 233))).join(' '),
        'NFD:3 NFC:2 Uni:2', "round $round: a Uni parameter takes every form";
    is take-nfd("hé".NFD), 'NFD', "round $round: an NFD parameter takes an NFD";
    is take-nfc("hé".NFC), 'NFC', "round $round: an NFC parameter takes an NFC";
    throws-like { take-nfd("hé".NFC) }, X::TypeCheck::Binding,
        "round $round: an NFD parameter refuses an NFC";
    throws-like { take-uni("hé") }, X::TypeCheck::Binding,
        "round $round: a Uni parameter refuses a Str";
}
