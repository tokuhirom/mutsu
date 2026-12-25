# A module's routine names the module's own types beside a program's namesakes

A type name written in a routine of a module now names the type the module
declares, also when the program that calls the routine has a type of the same
name (#24231):

```raku
unit module Shop;
class Item { method who { "Shop's" } }
our sub make { Item.new.who }          # called from a program with `class Item`
```

`make` used to build the program's `Item`. The same holds for a class, role,
subset or enum of a package, a `my class` of a module, the parents of a class or
role declared in the routine, and the default of an attribute.
