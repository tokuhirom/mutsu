use Test;

# What may follow a number literal without a space, and fractions as numbers
# (#23512).

plan 23;

for '1x 4', '0xFFx 2', '1e3x 2', '3min 4', '1if 1', '1for 1', '3R- 4', '3Rx 4', '1ff 0' -> $source {
    throws-like $source, X::Syntax::Confused, "$source is refused";
}
is EVAL('½x 2'), '0.50.5', 'a fraction ends without a digit';
is EVAL('5²x 2'), '2525', '... and so does a power';
is EVAL(':16<FF>x 2'), '255255', '... and a radix form';
is EVAL('sub postfix:<x>($a) { $a * 2 }; 5x'), 10, 'a declared postfix';
is EVAL('1..3').elems, 3, 'a symbol needs no space';

is 0xF½, 15.5, 'a fraction after a hexadecimal literal';
is 0xF², 225, 'a power of one';
is 0b1½, 1.5, 'a fraction after a binary literal';

isa-ok <½>, RatStr, '<½> is an allomorph';
is-deeply <¾ ½>.map(+*).List, (0.75, 0.5), '... in a list too';
is <-½>.raku, '"-½"', 'a signed fraction is a string';
is <-*>.raku, '"-*"', 'a word may start with a hyphen';
is "½" + 0, 0.5, 'a string that is one fraction is a number';
dies-ok { +"1½" }, '... but not one with more text';
