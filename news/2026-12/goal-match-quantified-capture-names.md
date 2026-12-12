# A quantified capture inside a `~` goal match is a list

`'[' ~ ']' [ $<v>=<.ident> ]+ | ''` gives `$<v>` as a list in rakudo even when the alternation takes the empty branch, because the name sits under a `+`. The analysis that decides which capture names are lists did not look inside a goal match (`open ~ close inner`), so `$<v>` was `Nil` there. An action that then ran `$<v>>>.Str` warned "Use of Nil in string context".

The analysis now treats a goal match as `open`, `inner` and `close` in sequence. ADT's type-parameter rule now builds the same empty lists as on rakudo. ADT still stops later, at a direct `trait_mod:<handles>` call, which #21244 tracks.
