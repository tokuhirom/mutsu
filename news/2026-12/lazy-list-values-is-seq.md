# `.values` of a lazy Array or List is a Seq

`my @a = 1..*; @a.values` answered the Array itself, where rakudo answers a
lazy `Seq` of its elements: `List.values`, and so `Array.values`, is
`Seq.new(self.iterator)`. The lazy step's `values` pull answered `self.list`
for every lazy receiver, which is `Any.values`. It now answers a lazy `Seq`
for a `List` or `Array` receiver, and keeps `self.list` for a lazy `Seq`,
whose `.values` is its `List` view on rakudo too (#20136).
