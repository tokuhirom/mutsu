# A lazy Seq can be iterated once

`my $s = (1..*).map(* + 1); $s.head; $s.head` died in Rakudo with
`X::Seq::Consumed` and answered twice here. The first call that iterates a lazy
`Seq` now takes its iterator, whatever made the Seq lazy (`.lazy`, `lazy`, an
endless sequence, `xx *`, a method of a lazy array). This covers methods,
`for`, `Z`, `X`, `flat`, `|$s` and assignment to an array. A Seq whose elements
are kept (`.cache`, or a read such as `$s[0]` and `$s.elems`) can be read again.

`my @a = $s` with a lazy Seq in `$s` makes an array of one element, the Seq.
