use Test;

# A typed array that a hash's element holds binds a `Str :@foo` of a multi
# (#25223, Getopt::Long).

plan 6;

multi m(*@, Str :fooo(:f(:@foo)), Bool :$bar) { "@foo[]" }

my %h;
%h<foo> = Array[Str].new("b", "c");
is m(|%h), 'b c', 'a flattened hash';
is m(foo => %h<foo>), 'b c', 'the element as an argument';
is m(|%h.Capture), 'b c', 'the hash as a Capture';
is m(|Capture.new(:list(["x"]), :hash(%h))), 'b c', 'a Capture made of it';

multi pos(Str @foo) { "@foo[]" }
is pos(|\($(Array[Str].new("a")))), 'a', 'an itemized array binds a positional one';
dies-ok { m(foo => $(Array[Int].new(1))) }, 'an array of another type does not';
