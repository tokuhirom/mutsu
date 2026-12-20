use Test;
plan 6;

# A container attribute's `is default(...)` declared in a parent class holds
# on subclass instances too (#22886).
class Parent { has @.items is default(-1); has %.h is default(7) }
class Child is Parent {}
class GrandChild is Child { has @.own is default(3) }
class Redecl is Parent { has @.items }

is Child.new.items[0], -1, 'an inherited @ attribute keeps its default';
is Child.new.h<x>, 7, 'an inherited % attribute keeps its default';
is GrandChild.new.items[0], -1, 'two levels down';
is GrandChild.new.own[0], 3, 'beside an own default';
is-deeply Redecl.new.items[0], Any, 'a redeclaration without a default has none';
is Child.new(items => [1, 2]).items[5], -1, 'after initialization from new';
