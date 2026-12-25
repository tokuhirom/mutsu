use Test;

# Only the vulgar fractions follow a number as a postfix; any other numeral
# with a fractional value is a term of its own (#24151).

plan 8;

is EVAL("1" ~ 0xBD.chr), 1.5,    'one half';
is EVAL("852" ~ 0x2189.chr), 852, 'zero thirds';
is EVAL("2" ~ 0x2151.chr), 19/9, 'one ninth';

for 0xF2F, 0xD73, 0x9F4, 0x2CFD -> $c {
    dies-ok { EVAL "1" ~ $c.chr }, "U+{$c.base(16)} is no postfix";
}
throws-like { EVAL 0x2467.chr ~ 0xF2F.chr }, X::Syntax::Confused,
    'two numerals side by side';
