use v6;
use Test;

# A quote character inside a regex code block that is not a string opener
# must not throw off the scan for the regex's end (#21791, from Spit's
# `S:g!...<?{ .match(/^<?[\\$"`]>/) }>...!\\$/!`).

plan 5;

ok "a" ~~ /a <?{ "a".match(/^<?[a"]>/) }>/,
    'a <?[...]> class with a " in a regex nested in a code block';

is (S:g!\\ [ <?[\\$"`]> || $ <?{ .match(/^<?[\\$"`]>/) }> ]!\\$/! given "a"),
    'a', "Spit's substitution parses";

is (S:g!a <?{ q["] }>!x! given "a"), 'x', 'a q[...] quote holding a "';

ok "b" ~~ /b <?{ q{ {"} }.chars == 5 }>/, 'a q{...} quote with nested braces';

my sub q($x) { $x }
ok "c" ~~ /c <?{ q(1) == 1 }>/, 'q(...) is still a call';
