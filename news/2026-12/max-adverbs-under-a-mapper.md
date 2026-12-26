# `.max(&by, :kv)` answers every element that ties

`.max` and `.min` with a mapper and one of `:k`, `:v`, `:kv`, `:p` list all the
elements that tie under the mapper: `<a bb cc>.max(*.chars, :kv)` is
`(1 bb 2 cc)`, as in Rakudo.
