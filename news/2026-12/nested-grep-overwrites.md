# A `.grep` inside another `.grep` no longer overwrites its array

`(7,).grep({ @m.grep(-> $x { $x > 1 }).elems })` left `@m` as `[7 7 7]`: an
inner `.grep` whose block takes a parameter read each element back from where
the outer one keeps its topic. The inner `.grep` could also be in a sub that the
outer block calls.
