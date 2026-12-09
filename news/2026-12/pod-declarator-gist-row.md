# A declarator block's `gist` is a method-table row

`&foo.WHY.gist` (the `#|`/`#=` documentation text) used to be answered by a class-name arm of the instance renderer. It is now `Pod::Block::Declarator`'s own `gist` row, where Rakudo declares it, and `.can('gist')` finds it (ADR-11276 §9.235).
