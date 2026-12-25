unit module TokenNamesLaterMulti;

my token comment { 'describe' <(.+?)> { 1 } }

our proto describe(|) is export {*}
multi describe(Int $) { 'int' }
multi describe(Str $) { 'str' }
