unit module OwnSubMaker;
sub quote($s) { "maker<$s>" }
multi sub kind(Int $) { 'maker int' }
multi sub kind(Str $) { 'maker str' }
our sub make-quoter() is export { -> $s { quote($s) } }
our sub make-block() is export { my &b = { quote($_) }; &b }
our sub make-sub() is export { sub ($s) { quote($s) } }
our sub make-kind() is export { -> $s { kind($s) } }
our sub make-with-my() is export { -> $s { my $t = quote($s); "$t!" } }
our sub make-nested() is export { -> $s { my &in = -> $x { quote($x) }; in($s) } }
