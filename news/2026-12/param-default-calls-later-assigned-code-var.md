# A parameter default calling `h()` reaches a later-assigned `my &h`

A parameter default or `where` clause that called `h()` under a `my &h`
compiled as a call by name, unlike the same call in the routine's body. When
`&h` was declared without an initializer and assigned afterwards
(`my &h; &h = sub {...}`), the default ran the unit's `sub h` instead, and a
block that did this once also broke a later block's `my &h = sub {...}`. The
default now calls the binding visible at the routine's declaration, as
`&h()` does. Closes #22041.
