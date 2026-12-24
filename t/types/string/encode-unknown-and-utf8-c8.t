use Test;

# #23511: .encode refuses an unknown encoding; utf8-c8 keeps every byte.

plan 17;

for "nosuch", "", "UTF_8", "utf-32" -> $name {
    throws-like { "a".encode($name) }, X::Encoding::Unknown, "encode('$name')",
        :$name, message => "Unknown string encoding '$name'";
}
throws-like { "".encode("nosuch") }, X::Encoding::Unknown, 'an empty string is no exception';
throws-like { "a".encode("nosuch", :replacement) }, X::Encoding::Unknown, 'with :replacement';
is-deeply "a".encode("UTF8").list, (97,), 'the case of a name does not matter';
is-deeply "é".encode("Latin-1").list, (233,), 'an alternative name';

for (65, 204, 129), (97, 226, 132, 171, 98), (68, 204, 135, 204, 163),
    (225, 132, 128, 225, 133, 161), (97, 254, 204, 129, 13, 10), (195, 129) -> @bytes {
    my $text = Buf.new(@bytes).decode("utf8-c8");
    is-deeply ("h" ~ $text).encode("utf8-c8").list, (104, |@bytes), "@bytes[] survive concatenation";
}
is Buf.new(65, 204, 129).decode("utf8-c8").chars, 3, 'bytes that are not NFC are characters';
is Buf.new(120, 204, 129).decode("utf8-c8").chars, 1, 'a mark that composes with nothing stays one';
nok Buf.new(65, 204, 129).decode("utf8-c8") eq "\xC1", 'it is not the composed letter';
