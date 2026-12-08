# Imports another `Style`, then loads the modules with `require` inside a
# routine (Getopt::Advance::Helper).
use RequireSigOwnScope::Utils;
unit module RequireSigOwnScope::Caller;
sub call-make() is export {
    require RequireSigOwnScope::Table <&make>;
    &make()
}
sub gen-signature() is export {
    require RequireSigOwnScope::Gen;
    ::('Gen').^lookup('new').signature.params[1].type.^name
}
sub own-style() is export { Style.new(y => 7).y }
