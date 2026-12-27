# `min` and `max` call a key function once for each value

`@a.min(&by)` and `@a.max(&by)` with a one-argument `&by` called it twice for every comparison. They now call it once for each value, in order, as Rakudo does, so a slow or counting key function runs as often as expected.
