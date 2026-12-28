use v6;
use Test;

# A list as the key type of a parameterized Hash (#25215).

plan 4;

is Hash.^parameterize(Int, (Str, Int)).^name, 'Hash[Int,(Str,Int)]', '.^parameterize with a list of key types';
is Hash[Int, (Str, Int)].^name, 'Hash[Int,(Str,Int)]', 'the type with a list of key types';
my Int %h{Str;Int};
ok %h.WHAT =:= Hash[Int, (Str, Int)], 'the type of a hash with two key dimensions';
nok %h.WHAT =:= Hash[Int, Str], 'is not that of one key type';
