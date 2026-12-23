use Test;

# Code that ends in `}` needs a separator before more text on its line
# (#23233); measured on rakudo 2026.09.

my @refused =
    'if 1 { } say 2',
    'if 1 { 1 } else { 2 } say 3',
    'unless 0 { 1 } say 2',
    'with 1 { 1 } say 2',
    'for 1 { } say 2',
    'for 1 { } for 2 { }',
    'while 0 { } say 2',
    'loop (;0;) { } say 2',
    'repeat while 0 { } say 2',
    'given 1 { } say 2',
    'given 1 { when 1 { 2 } say 3 }',
    '{ 1 } say 2',
    'class A { } say 2',
    'role R { } say 2',
    'my &f = -> { if 1 { 3 } 4 }',
    ;
my @accepted =
    "if 1 \{ }\nsay 2",
    'if 1 { }; 2',
    '{ if 1 { } }',
    '(if 1 { 1 })',
    'if 1 { } # comment',
    'class Kept { } if 1',
    'my $s = do { END { 1 } // 2 }',
    "if 1 \{ } \x0b 2",
    "if 1 \{ } \x0c 2",
    "if 1 \{ } \x85 2",
    "if 1 \{ } \x2028 2",
    "loop \{ last } \x2029 while 0 \{ }",
    ;

plan @refused + @accepted;

for @refused -> $code {
    throws-like { EVAL "sub never() \{\n$code\n}" }, X::Syntax::Confused, "refused: $code";
}
for @accepted -> $code {
    lives-ok { EVAL "sub never() \{\n$code\n}" }, "accepted: {$code.raku}";
}
