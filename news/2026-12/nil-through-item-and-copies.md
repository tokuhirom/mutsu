# `Nil` resets a variable however it arrives

- `$(Nil)`, `item(Nil)` and `Nil.item` answer `Any`, so `my $x = $(Nil)` holds
  `Any` and `my @a = $(Nil),` holds `[Any]`.
- `sub f($v) { my $x = $v; $x }` called with `Nil` answers `Any`, and so do
  `state $x = Nil` and a parameter `$v is copy`.
