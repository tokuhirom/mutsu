# Storing into an array attribute's element from outside is faster

`$obj.items[$i] = $value` through a generated accessor stores in place, as
`$obj.map<key> = $value` already did, instead of walking every shape an
assignment through a method can take.

An array that was grown past its end twice through an accessor (`$o.a[4] = 1;
$o.a[7] = 1`) now reports the skipped elements as missing. After the second
store, `$o.a[5]:exists` wrongly answered `True`.

`$obj.map<key> = "4"` now converts the value when the attribute has a coercion
type (`has Int() %.map`). It used to store the string.
