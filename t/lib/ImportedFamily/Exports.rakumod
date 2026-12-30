multi shared-name(Int $x) is export { "exported $x" }
multi shared-name(Bool $x) { "exported bool $x" }
sub call-exported($x) is export { shared-name($x) }
