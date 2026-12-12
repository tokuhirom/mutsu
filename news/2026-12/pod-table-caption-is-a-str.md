# `Pod::Block::Table.caption` is a Str

A table configured with `:caption<Table 1>` captioned with the configured list
`("Table", 1)` itself, so Pod::To::HTML (and Pod::To::Markdown, which renders
tables through it) printed `<caption>Table1</caption>`. The caption is now the
Str of the configured value, `"Table 1"`, as in rakudo; an uncaptioned table's
caption is the empty Str (#21439).
