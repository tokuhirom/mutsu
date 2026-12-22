# A class named under a package does not see that package's lexicals

`class M::Q { }`, declared after and outside `module M { }`, is not inside
M's body, so M's lexicals are not in scope in its methods. mutsu still let
the methods read them: after `module M { our constant DateTime = 5 }`, a
`DateTime` in a method of `M::Q` answered 5 instead of the core `DateTime`
type. A class's methods now see only the lexicals of the package bodies its
declaration is inside, as in rakudo (#22972).
