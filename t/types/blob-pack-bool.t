use Test;
use experimental :pack;

plan 3;

# A Bool packs as its numeric value (Avro's boolean encoding).
is-deeply pack("C", True), Buf.new(1), 'pack C True is byte 1';
is-deeply pack("C", False), Buf.new(0), 'pack C False is byte 0';
is pack("C", True).unpack("C"), 1, 'round trip through unpack';
