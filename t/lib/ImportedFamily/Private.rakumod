multi shared-name(Int $x) { "private $x" }
multi shared-name(Str $x) { "private str $x" }
sub call-private($x) is export { shared-name($x) }
