# A public attribute named `clone`, `gist` or `raku` is its class's accessor

`class A { has $.clone = 1 }; A.new.clone` answered a copy of the instance
instead of `1`, and `has $.gist` / `has $.raku` were hidden the same way: the
default instance rendering, the VM's clone lane and the cascade's `clone` arm
checked only for a declared *method* of the name. They now also defer to a
public attribute's accessor, as Rakudo's method resolution does, so the
accessor wins over `Mu`'s method by direct and dynamic name and through
inheritance (ADR-11276 §9.236).
