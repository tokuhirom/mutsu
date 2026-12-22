# A module's own `multi` and a script's `multi` of the same name no longer mix

A `multi sub` declared in a module's package and one of the same name in the
script were ranked together when the module called it, so the module died with
`Ambiguous call to ...`, or ran the script's candidate. The module's calls now
see its own candidates only. A `multi` the script adds to a family it imported
still joins that family, for the module too, as in Rakudo (#23058).
