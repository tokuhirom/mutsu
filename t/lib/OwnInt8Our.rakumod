# The same, declared `our` (#24752).
unit module OwnInt8Our;

subset int8 is export of Int where -128 <= * <= 127;
