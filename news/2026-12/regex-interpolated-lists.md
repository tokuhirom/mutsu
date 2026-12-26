# Lists as parts of a regex

- `<{ code }>` with a list is an alternation of its elements, each of them
  regex source: `"a6" ~~ / a <{ '\d', 'q' }> /` matches. The strings were
  literals, and a `Range` or a lazy list was one string.
- A regex can use an array that it declares: `@x`, `<@x>`, `<?@x>`, `<!@x>` and
  `<y=@x>` after `:my @x = 5, 6;`, and `<y={ $x }>` after `:my $x`. They read
  a variable from outside the regex, or none.
- `<.@x>`, `<?@( code )>` and `<?$( code )>` work.
- Code in a string that comes from data is refused without
  `use MONKEY-SEE-NO-EVAL` in every form that takes regex source. `<@x>`,
  `<y=@x>`, `<y=$x>`, `<$( code )>` and `<@( code )>` ran it. The code of a
  `Regex` value runs, also in `<{ /a { … }/ }>`, which was refused.
