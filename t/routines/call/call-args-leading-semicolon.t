use Test;

# A leading `;` in an argument list opens an empty first slice, and the next
# slice starts with an ordinary argument (ArrayHash's `ArrayHash.new(;$m)`,
# found by the REA-only ecosystem sweep).

plan 5;

sub lol(**@a) { @a.raku }
is lol(;1), '[(), (1,)]', 'f(;x)';
is lol(;1, 2; 3), '[(), (1, 2), (3,)]', 'f(;x, y; z)';
is lol(;), '[(), ()]', 'f(;)';
is lol(;;1), '[(), (), (1,)]', 'f(;;x)';

class C { method new(*@a, *%h) { @a.elems ~ '|' ~ %h.elems } }
is C.new(;True), '1|0', 'method call with a leading semicolon';
