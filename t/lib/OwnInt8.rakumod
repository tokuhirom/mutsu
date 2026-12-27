# A `my` type spelled like a native one, exported by its trait (#24752).
unit module OwnInt8;

my subset int8 is export of Int where -128 <= * <= 127;
