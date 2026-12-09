# A colon pair after a `use` positional is an import tag

`use Typesafe::XHTML::Writer ExtendedHTML, :span` handed `:span` to the
module's `sub EXPORT` as a second positional, which died with "Too many
positionals passed". A colon pair in a `use` argument list is an import tag
wherever it stands, before or after the positionals, and only the
positionals reach `sub EXPORT`, as in rakudo. Both `:tag` and `tag => 1`
spellings count.

A related gap is #20688: when a `use` has positionals, rakudo no longer
imports the module's `DEFAULT` symbols, but mutsu still does.
