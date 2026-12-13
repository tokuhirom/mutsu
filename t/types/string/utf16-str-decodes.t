use Test;

# `utf16` is an encoded string like `utf8`: its `Str`/`Stringy` decode
# rather than die with X::Buf::AsStr, so it joins and interpolates as text
# (Xmav::JSON builds `\uXXXX` escapes as `utf16.new(...)` and joins them).

plan 6;

my $u = utf16.new(0x263A);
is $u.Str, '☺', '.Str decodes';
is ~$u, '☺', 'prefix ~ decodes';
is "<$u>", '<☺>', 'interpolation decodes';
is ('a', utf16.new(0x41), 'b').join, 'aAb', 'join decodes';
is utf16.new(0xD83D, 0xDE00).Str, '😀', 'a surrogate pair decodes to one char';
throws-like { Blob.new(65).Str }, X::Buf::AsStr, 'a plain Blob still refuses';
