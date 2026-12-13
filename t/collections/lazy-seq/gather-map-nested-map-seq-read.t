use Test;

# A `.map` over a gather whose callback returns another `.map`/`.grep` Seq:
# `.flat`, `.raku` and `.gist` force the outer list and must then run the
# nested Seqs too, not read them as empty (#21996, DOM::Tiny
# t/065-dom-real-world-table.t).

plan 7;

is (gather { take 1; take 2 }).map({ ($_, 10).map({ $_ + 1 }) }).flat.List,
    (2, 11, 3, 11), '.flat runs the nested .map Seqs';
is (gather { take 1; take 2 }).map({ ($_, 10).map({ $_ + 1 }) }).flat.elems,
    4, '.flat.elems counts the nested elements';
is (gather { take 1 }).map({ (1, 2, 3).map({ $_ }) }).raku,
    '((1, 2, 3).Seq,).Seq', '.raku renders the nested .map Seq';
is (gather { take 1 }).map({ (1, 2, 3).map({ $_ }) }).gist,
    '((1 2 3))', '.gist renders the nested .map Seq';
is (gather { take 1 }).map({ (1, 2, 3).grep({ $_ > 1 }) }).Str,
    '2 3', '.Str renders a nested .grep Seq';
my @r = (gather { take 1; take 2 }).map({ ($_, $_).map({ $_ * 3 }) }).flat.map({ $_ + 1 });
is-deeply @r, [4, 4, 7, 7], 'a stage after .flat sees the nested elements';
is (gather { take 1 }).map({ (1, 2, 3).map({ $_ }).cache }).raku,
    '((1, 2, 3),).Seq', 'a nested .cache List renders its elements';
