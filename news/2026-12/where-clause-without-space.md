# `where{...}` without a space

The grammar reads `<.ws> 'where' <.ws>`, so a `where` clause needs no
whitespace before a following `{` or `(`. mutsu demanded at least one space at
every where-clause site, and `subset Op of Str where{...}` died with "Two terms
in a row". That one line in XML::XPath's `Types.pm6` kept XML::XPath,
XML::Rabbit and File::XML::DMARC::Google from loading. All three now match
rakudo on every file rakudo passes. The fix covers subsets, inline subset terms,
parameters, pointy parameters, variables, attributes and destructuring.
