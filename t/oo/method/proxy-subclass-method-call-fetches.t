use Test;

plan 7;

# A method call on a variable bound to a Proxy subclass instance reads the
# container: it calls the method on the FETCHed value. Only the `.VAR` object
# reaches the subclass's own methods (#22279).

my class P is Proxy {
    method elems     { 'P.elems' }
    method Str       { 'P.Str' }
    method only-here { 'only' }
    method via-self  { self.elems ~ '/' ~ self.VAR.elems }
}

my $p := P.new(FETCH => -> $ { 42 }, STORE => -> $, $ { });

is $p.elems, 1, 'a builtin method name runs on the FETCHed value';
is $p.Str, '42', '.Str stringifies the FETCHed value';
is $p.VAR.elems, 'P.elems', '.VAR reaches the subclass method';
is $p.VAR.Str, 'P.Str', '.VAR.Str reaches the subclass method';
dies-ok { $p.only-here }, 'a subclass-only method is not found on the FETCHed value';
is $p.VAR.only-here, 'only', '.VAR reaches a subclass-only method';
is $p.VAR.via-self, '1/P.elems', 'self inside the method FETCHes; self.VAR does not';
