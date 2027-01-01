# A backreference to a group that did not match fails

`"ab" ~~ / (x)? $0 b /` matched `b`: `$0` of a group that took no part in the
match counted as the empty text. It fails now, as in Rakudo. A group that
matched nothing, as in `(x*) $0`, still has the empty text (#25936).
