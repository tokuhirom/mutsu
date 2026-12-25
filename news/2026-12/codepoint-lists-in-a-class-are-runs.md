# A list of codepoints in a character class is a run

`<[\x[41,42]]>` and `<[\c[NAME, NAME]]>` match the listed characters one after
the other, as Rakudo does and as `/\x[41,42]/` does outside a class. Each used
to be an entry of its own, so `"A" ~~ /<[\x[41,42]]>/` matched (#24037).
