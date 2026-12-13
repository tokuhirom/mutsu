# A module's CHECK phaser sees the types the module declares after it

A `CHECK` phaser in a module now runs after every type the module declares
exists, as in rakudo, where a `CHECK` runs at the end of the module's
compilation. So `(CHECK ::('Later')).new` in a method of an earlier class
finds a class declared further down the file (Intl::BCP47's
`Extension.new`), and a top-level `CHECK` that looks a later class up by name
finds it too, instead of failing with `No such symbol`.
