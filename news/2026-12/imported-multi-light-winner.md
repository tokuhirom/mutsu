# An imported multi family's winner takes the light call path

The winner of a multi family imported from a module (`use Mod; f(...)` where
`Mod` exports a `proto` and `multi`s) always bound its arguments with the
general binder; only an operator family's winner took the light bind. A
settled loaded module's routine now takes it too (#22860).

For Math::NIntegrate's `numerical($n, Num)` called from the importing script,
a call went from about 46,500 to 27,800 instructions.
