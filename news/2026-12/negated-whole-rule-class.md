# `<-ws>` takes the rule away, not a character

`<-ws>`, `<-wb>` and `<-ww>`, alone or beside other parts of a class
(`<+[a..z]-ws>`), match a character at which the rule does not match, as in
Rakudo: `"abc def" ~~ /<-ws>+/` is `bc`. They took away the whitespace
characters only (#23669).
