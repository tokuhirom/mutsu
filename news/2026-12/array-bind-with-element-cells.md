# Binding an array that holds element cells keeps the binding

`my @n := @!attr` copied the attribute's Array instead of binding it once the
Array held element cells, which a `for @n { .meth }` loop or an `@a[0] := $x`
element bind leaves behind. The `@` bind store took "some element is a cell"
as the sign of a bound slice (`my @s := %h<a b>`) and flagged a copy, so a
later `@n.push` grew the copy and the attribute stayed behind.

A bound slice is a `List` of another container's cells, so the store now marks
only a `List`; a real `Array` is a container the program already holds and is
bound as it is. This was Alma's load blocker: `Alma::OpScope.install` binds
`@namespace := ... ?? @!infixprec !! @!prepostfixprec`, walks it with `for`,
then pushes the new precedence level, and from the fourth operator on the push
was lost (#20674).
