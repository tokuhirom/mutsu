unit module SubscriptWithAdverb;

# For t/collections/subscript/user-subscript-defers-to-the-built-in.t.
class H does Associative {
    method AT-KEY($k)     { "v$k" }
    method EXISTS-KEY($k) { True }
}
multi postcircumfix:<{ }>(H:D \h, \key, *%a) is raw is default is export {
    return 'all' if %a<all>;
    nextsame
}
