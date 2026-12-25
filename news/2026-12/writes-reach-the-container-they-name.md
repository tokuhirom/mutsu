# Writes reach the container they name

`@a[*]` and `%h{*}` give a new List that holds the containers of the elements,
so `my $r = @a[*]` is no longer the Array itself (#23718). `my $t := @a;
$t += 3` stores into `@a`, and so do an assignment through an `is rw` method
that answers an outer Array or Hash, `Pair.new("a", $v = 3)`, and `[&op]=` with
a routine that is a parameter (#23611). `$(5)`, `$x.item` and `$.attr` can be
passed to an `is rw` parameter in every argument position, named and
parenthesized ones included (#23360).
