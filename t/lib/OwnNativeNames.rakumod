# Fixture for t/modules/import-export/import-subset-spelled-like-int8.t
# (#24726): subsets spelled like native types, handed out by a hook under keys
# it computes, as Native::Overflow does.
my subset int8  of Int where -128 <= $_ <= 127;
my subset uint8 of Int where 0 <= $_ <= 255;
my sub EXPORT(*@types) {
    @types = <int8 uint8> unless @types;
    Map.new( @types.map({ $_ => ::($_) }) )
}
