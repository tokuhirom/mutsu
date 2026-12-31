# A block made in a `.map` callback writes the element later

`await @a.map: { start { $_++ } }` changes `@a`. The write of a block that ran after the
callback had returned was lost, in `.map`, in `.grep` and in `@a».&{ … }`.
