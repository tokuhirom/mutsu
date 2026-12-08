# Imports another `Style`, then loads the package-less modules.
use ClassOwnName::Utils;
unit module ClassOwnName::Caller;
use ClassOwnName::Table;
sub call-make() is export { make(style => 'none') }
sub call-own-name() is export { own-name() }
sub own-style() is export { Style.new(y => 7).y }
sub call-line-width() is export { line-width() }
