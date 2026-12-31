# A metaobject of a custom metaclass knows its type

With a metaclass of the program's own (`class MyHOW is Metamodel::ClassHOW { }`, installed
through `EXPORTHOW::SUPERSEDE`), a metamethod called on the metaobject without arguments, such
as `Foo.HOW.archetypes`, was asked of no type at all and died with "No such method 'archetypes'
for invocant of type 'Nil'". It is now asked of the type that the metaobject was made for, as
for a built-in metaclass. `AttrX::Mooish` asks this of the type of every attribute (#25893).
