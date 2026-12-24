# The shape of JSON::Fast: the routines live in the package, and a hook hands
# them out by their full names.
module AliasHead::Nested {
    our $answer = 42;
    our @list = 1, 2;
    our proto sub to-json($x) {*}
    multi sub to-json($x) { "nested $x" }
    our sub twice($x) { 2 * $x }
    class Inner { method m { 'inner' } }
}

sub EXPORT(*@_) {
    Map.new(
        '&to-json' => &AliasHead::Nested::to-json,
        '&twice'   => &AliasHead::Nested::twice,
    )
}
