# Constructors with type-name defaults and `:D` attributes are faster

`submethod BUILD(:$!x = Num)` (a parameter whose default is a type name) and
attributes declared with a `:D` smiley (`has UInt:D $.d`) now take the short
construction path that constant defaults already used. Before, either one sent
the whole `BUILD` or `TWEAK` call through the general parameter binder.
