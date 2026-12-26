# Unknown encoding names are refused

`.encode`, `.decode`, `slurp`, `open` and the like took every label of the web's
encoding standard (`big5`, `shift-jis`, `cp1252`, ...), which rakudo refuses with
"Unknown string encoding". mutsu now knows the same encodings and aliases as
rakudo; `l1`, `cp819`, `utf8c8`, `gb2312` and `gb18030` are found by
`Encoding::Registry`, too.
