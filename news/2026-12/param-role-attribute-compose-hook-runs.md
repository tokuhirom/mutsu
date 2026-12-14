# A parametric role attribute's `compose` hook runs again

```raku
use AttrX::Mooish;
my role FooRole[::T] { has T $.attr is mooish(:lazy, :clearer, :predicate); method build-attr { T.new } }
my class Foo does FooRole[Int] { }
Foo.new.has-attr;   # works again (was "No such method 'has-attr'")
```

Since a composed role's body runs after the class body (#21526), a
parametric role's attribute traits make the class's copy of the attribute's
meta-object only then, after the class body had already fired its
attributes' `compose` hooks. The hooks that late trait run queued were
dropped, so `AttrX::Mooish::Attribute.compose` never installed the clearer and
predicate methods, and the dist's `t/020-role.rakutest` and
`t/020-role.custom.rakutest` regressed in the ecosystem sweep. The deferred
role body now fires them itself. Closes #22144.
