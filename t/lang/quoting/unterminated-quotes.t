use Test;

# A quote or substitution without its end is refused. `S/abc/d` and `tr/abc/d`
# used to run, and `q/abc` was read as a division.

plan 25;

for 'q/abc', 'Q/abc', 'qq/abc', 'qw/a b', 'q|abc', 'q:w/abc' -> $code {
    throws-like $code, X::Comp::AdHoc, $code, message => /"Couldn't find terminator"/;
}
for 's/abc/d', 'S/abc/d', 'ss/abc/d', 's:g/a/b' -> $code {
    throws-like $code, X::Syntax::Malformed, $code, message => /"Malformed Replacement part"/;
}
for 's/abc', 'S/abc', 's{abc' -> $code {
    throws-like $code, X::Comp::Group, $code;
}
for 'tr/abc/d', 'TR/abc/d', 'tr{abc}' -> $code {
    throws-like $code, X::Comp::AdHoc, $code, message => /"Malformed replacement part"/;
}
throws-like 'tr/abc', X::Comp::AdHoc, 'tr/abc', message => /"Couldn't find terminator"/;
throws-like 's{abc} "b"', X::Syntax::Missing, 's{abc} "b"';

# A declared name wins over the quote.
is EVAL('sub q { 7 }; q/7'), 1, 'sub q';
is EVAL('my \s = 6; s/3'), 2, 'a sigilless s';
is EVAL('sub f(\s) { if s { 1 } else { 2 } }; f(0)'), 2, 'a parameter s before a block';
is EVAL('role R[::S] { method m(S $x --> S) { $x } }; R[Int].new.m(3)'), 3, 'a type capture S';
is EVAL('sub f(::S $x, $y) { given $y { when S { 1 }; default { 2 } } }; f(3, 4)'), 1,
    'a type capture S before a block';
is EVAL('enum E <s m>; given s { when s { 1 }; default { 2 } }'), 1, 'an enum value s';
is EVAL('my %h = s => 1, q => 2, tr => 3; %h<s q tr>.join'), '123', 'pair keys';
