# An `EXPORT` hook for t/vm/scope/redeclaring-an-imported-name.t.
sub EXPORT($name) { %( "&$name" => sub { 'hooked' }, '$always' => 5 ) }
