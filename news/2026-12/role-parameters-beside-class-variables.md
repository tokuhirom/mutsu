# Role parameters beside class variables, and `where` in expressions

- A class that declares a `my` variable of the name of a parameter of a role it
  composes (`role W[$k] {...}; class C does W["x"] { my $k = "cls" }`) had the
  two swapped: the role's methods read the class's variable and the class's
  methods the role's argument. Each now reads its own.
- The parameters of a role were visible in the methods of the composing class
  and of its parents. Only the role's own methods see them.
- `if (my $x where * > 3 = 2)`: the condition of a declaration inside an
  expression was never checked. It now is, on the declaration and on every later
  store.

A metaclass that adds a composed method back, as the `monitor` of OO::Monitors does with every
method of its class, still adds a method of the role: it sees the role's type parameters.
