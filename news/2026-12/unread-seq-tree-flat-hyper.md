# `.tree`, `.flat`, `.hyper` and `.race` wait until they are read

```raku
my $t = (1..3).map({ print $_; ($_, $_) }).tree;     # prints nothing yet
my $f = (0, (1..3).map({ print $_; $_ })).flat;      # neither
my $h = (1..3).map({ print $_; $_ }).hyper;          # neither
say gather { take ($_, $_) for 1..3 }.tree(*.join("|"), *.sum);  # 2|4|6
```

These ran the whole callback at the call. Now `.tree` and `.flat` of a List
read one element at a time, `.hyper` and `.race` run when their sequence is
first read, and `.tree(&closure)` works on a `gather`. The truth and the
`.raku` of a hyper or race sequence no longer read it, and
`$seq.race(:0batch)` no longer spends `$seq` (#24307).
