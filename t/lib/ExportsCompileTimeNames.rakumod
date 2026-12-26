# `sub EXPORT` hands names with a `?` twigil to the unit that uses it.
sub EXPORT () {
    Map.new:
        '$?FOO-X' => 42,
        '@?LIST'  => (1, 2),
        '%?MAP'   => %(a => 1),
        '&?CODE'  => sub ($n) { $n + 1 }
}
