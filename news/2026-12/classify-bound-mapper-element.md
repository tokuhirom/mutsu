# `classify` reads a mapper element that something was bound to

After `my $r := @m[0]`, `categorize(@m, 0, 1)` took the list `<a b>` in `@m[0]`
as the one key "a b", and `classify` died with "Mixed-level classification is
not supported". The element's container is now read as the list it holds.
