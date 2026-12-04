use Test;

# `:k` (return the sorted indices) belongs to `List.sort` / `Seq.sort`. A
# receiver whose `sort` is `Any`'s -- a Range, a Hash, a Set, a Bag, a Str --
# swallows it and sorts as usual (#20219). Checked against rakudo 2026.11.

plan 12;

is-deeply (1..3).sort(:k), (1, 2, 3).Seq, 'a Range ignores :k';
is-deeply (3..1).sort(:k), ().Seq, 'an empty Range ignores :k';
is-deeply %(a => 1, b => 0).sort(:k).List, (a => 1, b => 0), 'a Hash ignores :k';
is-deeply set(3, 1).sort(:k).map(*.key).List, (1, 3), 'a Set ignores :k';
is-deeply 'cba'.sort(:k), ('cba',).Seq, 'a Str ignores :k';

is-deeply (1, 3, 2).sort(:k), (0, 2, 1), 'a List honours :k';
is-deeply [1, 3, 2].sort(:k), (0, 2, 1), 'an Array honours :k';
is-deeply (1, 3, 2).Seq.sort(:k), (0, 2, 1), 'a Seq honours :k';
is-deeply (1..3).list.sort(:k), (0, 1, 2), 'a Range made a List honours :k';

is-deeply sort((1..3), :k), (1, 2, 3).Seq, 'sub sort of a lone Range ignores :k';
is-deeply sort(3, 1, 2, :k), (1, 2, 0), 'sub sort of several values honours :k';
is-deeply sort([3, 1, 2], :k), (1, 2, 0), 'sub sort of a lone Array honours :k';
