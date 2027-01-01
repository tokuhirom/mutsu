# `.map({ $_ })` given to a routine is as cheap as before

`f(@a.map({ $_ }))` hands the containers of `@a` to `f`, so that `f` can write
them. It built a list for each element to do so. The elements are now handed on
as they are. A parameter `@l` that is given `@a.batch(2)` refuses
`@l[0] = 9` again, as in Rakudo.
