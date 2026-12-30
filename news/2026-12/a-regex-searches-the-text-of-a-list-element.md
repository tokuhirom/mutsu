# A regex searches the text of a list element

`.grep(/x/)`, `.first(/x/)` and `@list ~~ /x/` searched one level deeper than
Rakudo when an element was itself a list, a hash or a pair:

```raku
my @a = [1, 2], [3, 4];
say @a.grep(/"1 2"/);   # ([1 2]) (was ())
say @a.grep(/^2/);      # () (was ([1 2]))
```

They now search the element's `Str`. `.grep(/x/, :k)`, `:kv` and `:p` still ask
the regex about the element itself, which searches the list inside, as in Rakudo.
