use Test;

# A Unicode property argument may be quoted with corner brackets, like any
# other string: `<:Block(｢Basic Latin｣)>` names the "Basic Latin" block
# (SQL::Lexer's `ascii-digit` regex).

plan 5;

ok  "5" ~~ /^ <:Block(｢Basic Latin｣)> $/, 'corner-quoted Block argument matches';
nok "٥" ~~ /^ <:Block(｢Basic Latin｣)> $/, 'corner-quoted Block argument rejects another block';
ok  "5" ~~ /^ <:Block('Basic Latin')> $/, 'single-quoted Block argument still matches';
ok  "5" ~~ /^ [<:N> & <:Block(｢Basic Latin｣)>] $/, 'corner-quoted argument inside a conjunction';

grammar G {
    regex ascii-digit { <:N> & <:Block(｢Basic Latin｣)> }
    token TOP { <ascii-digit>+ }
}
ok G.parse("0042"), 'grammar token built on the corner-quoted property parses';
