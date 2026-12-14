# A routine mixin like `is native` no longer walks every class and routine

NativeCall's `is native` trait mixes `NativeCall::Native[$r, $lib]` into each
routine it marks, and every such mixin composes a class of its own. Two
steps of that composition took a copy of every name the program had
registered, whatever the composed body contained: the parametric role body
copied every class name, to find the classes it declared, and the class body
copied every routine name, to find the subs it declared. Neither copy was
used when the body declares no class and no sub, which is the case for every
`is native` mixin.

The role body now keeps a cheap copy of the class table and diffs it only
when its key set moved, and the class body takes its routine snapshot only
when it holds a `sub`, `use` or `import`. A warm load of
`Gnome::Gtk3::ApplicationWindow`, which applies `is native` 1,105 times, went
from 19.82G to 16.84G instructions (-15%) on a release build.
