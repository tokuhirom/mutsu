use Test;
plan 2;

grammar G {
    token word { ab }
    rule digit { \d }
}

ok "ab" ~~ /<G::word>/, 'a token called by its qualified name';
ok "7" ~~ /<G::digit>/, 'a rule called by its qualified name';
