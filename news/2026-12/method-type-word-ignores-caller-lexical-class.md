# A method no longer sees its caller's `my class` through a bare type word

A method of a class declared at a compunit's top level ran on a frame chained
over its caller's, and unlike a top-level `sub` its frame did not hide the
names a calling mainline block declares. So a block's `my class Node` answered
the method's bare `Node`, and the per-site bareword memo kept that answer after
the block had ended (a later `augment class Node` then missed). The same leak
let `::('$x')` in such a method read a calling block's `my $x`.

Top-level class methods now take the same hidden set a top-level sub gets
(`unit_hidden_lexicals`), and every method frame that links to the unit
applies it (`link_frame_to_code_unit`). Closes #22680.
