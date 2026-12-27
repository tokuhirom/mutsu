# `$k := $z` in a routine keeps the container it was bound to

When a routine bound a name or an element to an outer variable (`$k := $z`,
`@k[0] := $z`, `%k<a> := $z`) and `$z` was bound to something else later, `$k`
followed it. Swapping two variables by binding (`my $t := $a; $a := $b;
$b := $t`) in a sub therefore left both names on one container. The name now
takes the container `$z` is bound to at that moment, as in Rakudo.
