# Members of a composed role keep the arguments they were composed with

`role O[::X] does I[X, 3]` now hands its own parameter and the values beside it
to `I`, whatever the two roles call their parameters. Before, a class kept one
flat table of role parameters: a value among forwarded arguments was lost, two
roles with a parameter `K` shared one `K`, and `does I[Str] does I[Int]` in a
role answered `Int` for both.

The attributes a role gets from a role it does are checked, too.
`role I { has Int $.a }; role O does I { }; O.new(a => "x")` was accepted, and
`has T $.a` reached through a forwarding role refused every value (#23737).
