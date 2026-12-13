use Test;

# In a slash-delimited regex, a combined character class whose later group
# holds a literal `/` after a named item (`<+[x] -digit +[/]>`) does not end
# the regex at that `/` (TXN::Parser's `asset-symbol` token).

plan 6;

ok  '/' ~~ /^ <+[x] -digit +[/]> $/, 'a named item, then a group with a slash';
ok  'x' ~~ /^ <+[x] -digit +[/]> $/, 'the first group still matches';
nok '5' ~~ /^ <+[\d] -digit +[/]> $/, 'the named item still subtracts';
ok  'a/b.c' ~~ /^ <+[\D] -[+] -[\s] -punct +[./]>+ $/, 'the TXN::Parser asset-symbol class';
ok  '/' ~~ /^ <+[x] -:Nd +[/]> $/, 'a property item before the slash group';
ok  '/' ~~ /^ <+[x] - digit + [/]> $/, 'spaced operators';
