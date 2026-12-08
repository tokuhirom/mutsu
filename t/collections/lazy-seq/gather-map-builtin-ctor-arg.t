use Test;

# A builtin constructor reads a `.map` / `.grep` over a gather passed as a
# positional argument through to its end (#20564).

plan 8;

is-deeply Buf.new((gather { take 7; take 8 }).map(* + 1)), Buf.new(8, 9), 'Buf.new';
is-deeply Blob.new((gather { take 7 }).map({ $_ })), Blob.new(7), 'Blob.new';
is-deeply Set.new((gather { take 7 }).map({ $_ })), set(7), 'Set.new';
is-deeply Set.new((gather { take 7 }).grep({ True })), set(7), 'Set.new over grep';
is-deeply Bag.new((gather { take 7 }).map({ $_ })), bag(7), 'Bag.new';
is-deeply Array.new((gather { take 7 }).map({ $_ })), [7], 'Array.new';
is-deeply Buf.new((gather for 1, 2 -> $x { take Buf.new($x, $x) }).map({ |$_[0..*] })),
    Buf.new(1, 1, 2, 2), 'Buf.new of slipped Buf pieces (Net::OSC)';
isa-ok Array.new((1..*).map({ $_ })), Array, 'an infinite map stays lazy';
