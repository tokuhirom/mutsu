# The reason of a broken promise shows every element of a long `gather`

```raku
my $p = Promise.new;
$p.break(((gather { take 'x' for ^300 }), 'z'));
try await $p;
say $!.message.chars;   # 601, was 203
```
