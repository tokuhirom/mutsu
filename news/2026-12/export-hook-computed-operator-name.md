# A computed operator name in `sub EXPORT` parses

A module whose `sub EXPORT` builds an operator's name at run time
(`"&infix:<$n>" => sub ...`) now hands that operator to the importing unit's
parse, as a literal name already did. The parse-time load reads the map the
hook returned for the `use` instead of relying on a scan of the module's
source, which cannot evaluate the name (#21118).
