# Native variables and object hashes check what they are assigned

- A native variable stores the native value that is assigned to it: `my str $s = <3>`
  holds `"3"`, and a value of another kind (`my int $i = 3e0`, `6 / 2`) is refused
  with the message Rakudo gives (#23382).
- `my %h{Int} = {1 => 2}` and `my %h{Int} := {1 => 2}` die: the keys of a plain Hash
  are strings. `my %h{Str()} = 1 => 2` converts its keys (#23382).
