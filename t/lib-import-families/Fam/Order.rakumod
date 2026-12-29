unit module Fam::Order;
my enum Fam::Endian is export <Native Little Big>;
role Packing[Fam::Endian $e = Native] is export {
    method endian { $e }
    method is-native(Fam::Endian $x = Native) { $x === Native }
}
