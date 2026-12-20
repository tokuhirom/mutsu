# A multi candidate with a failing omitted named subset parameter falls through

`multi p(Ex :$s, :$k)` with `subset Ex of Str where .defined` was selected
for `p(:k(1))` and then died binding `$s`, because the omitted `:$s` binds
its implicit default (`Str`), which the subset rejects. As in rakudo, the
dispatcher now treats that candidate as a non-match and picks the next one
(`multi p(:$k)`), as it already did for an omitted positional (#22950).
