# An inherited container attribute keeps its `is default`

`class Parent { has @.items is default(-1) }; class Child is Parent {}` gave
`Child.new.items[0]` as `(Any)`: the element default was looked up under the
instance's class, but it is registered under the class that declared the
attribute. It is now looked up under the declaring class (#22886).
