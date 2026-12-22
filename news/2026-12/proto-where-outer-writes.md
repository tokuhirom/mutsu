# A proto's `where` clause keeps its writes to outer variables

A `where` clause on the parameter of a bodyless proto (`proto sub g(Int $x where { $k++; True }) {*}`) ran, but its write to an outer variable was lost after the call unless some other routine also wrote that variable. The variable is now boxed the way a named sub's write boxes it, so `$k` counts the calls as in rakudo.
