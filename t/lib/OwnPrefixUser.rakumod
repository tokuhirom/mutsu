unit module OwnPrefixUser;
need OwnPrefixBase;
multi prefix:<kk>(Str $x) is export { "S$x" }
sub bc($x) is export { &prefix:<kk>($x) }
