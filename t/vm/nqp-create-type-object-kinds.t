use v6;
use nqp;
use Test;

# `nqp::create` of a type object decides how to allocate from one per-type
# memo, the BOOT test included (#8673). Every kind it can answer, asked twice
# so the second answer comes from the memo.

plan 16;

for ^2 -> $round {
    my $ba := nqp::create(nqp::bootarray);
    nqp::push($ba, 42);
    is nqp::elems($ba), 1, "BOOTArray is an empty raw array (round $round)";

    my $bh := nqp::create(nqp::boothash);
    nqp::bindkey($bh, 'k', 7);
    is nqp::atkey($bh, 'k'), 7, "BOOTHash is an empty raw hash (round $round)";

    my $nfd := nqp::create(NFD);
    is $nfd.^name, 'NFD', "NFD keeps its form (round $round)";

    my $uni := nqp::create(Uni);
    nqp::push_i($uni, 65);
    is $uni.list.join(','), '65', "Uni is an empty codepoint store (round $round)";

    my %h := nqp::create(Hash);
    %h<a> = 1;
    is %h.elems, 1, "Hash is a usable empty Hash (round $round)";

    my class Point { has $.x; has $.y }
    my $p := nqp::create(Point);
    nok $p.x.defined, "a class instance has no attribute set (round $round)";

    my $from-instance := nqp::create($p);
    is $from-instance.^name, $p.^name, "an instance operand creates its class (round $round)";

    my $nfc := nqp::create(NFC);
    is $nfc.^name, 'NFC', "NFC keeps its form (round $round)";
}
