use v6;
use Test;

# `[` or `{` after an interpolated variable opens a subscript, and `.'` a
# quoted method name, whatever follows (#23190).

plan 16;

my $a = [1, 2];
my %h = a => 5;
my $s = 'abc';

is "$a[1]", '2', 'an index';
is "$a[1 - 1]", '1', 'an expression';
is "%h{'a'}", '5', 'a key';
is "$s.'uc'()", 'ABC', 'a quoted method name';
is "$s\[1", 'abc[1', 'an escaped bracket is text';
is "$s\.'x", "abc.'x", 'an escaped dot is text';
is "$s.", 'abc.', 'a dot is text';

for ｢"$a[+]"｣, ｢"$a[-]"｣, ｢"$a[)]"｣, ｢"$a[0 +]"｣, ｢"$a[1"｣, ｢"$a{+}"｣, ｢"%h{+}"｣ -> $code {
    throws-like "my \$a = [1, 2]; my %h; $code", X::Comp, $code;
}
throws-like ｢my $s = 'abc'; "$s.'uc x"｣, X::Comp::FailGoal, 'an unclosed method name',
    message => /"Unable to parse expression in single quotes; couldn't find final \"'\""/;
throws-like ｢my $s = 'abc'; "it is $s.'"｣, X::Comp::FailGoal, 'a quote at the end of the string';
