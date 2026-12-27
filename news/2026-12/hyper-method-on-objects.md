# `@objects».name` and joining objects no longer take the slow road

`@points».x` on a list of objects ran the interpreter's whole method dispatch
for every element, about fifteen times what the plain `$point.x` costs. Each
element is now answered the way the plain call answers it: by the attribute
read for an accessor, by the remembered call for a user method.

`@objects.join` does the same for the `Str` method of each element, and
`@paths.join`, `@dates.join` ask the built-in `Str` directly.

A method that collects its arguments, `method m(*@args, :$named)`, is now
remembered by the place that calls it, like any other method.
