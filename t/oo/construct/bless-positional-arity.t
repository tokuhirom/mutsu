use Test;

plan 7;

class Direct {}
throws-like { Direct.bless(1) }, X::AdHoc,
    message => /'Too many positionals passed; expected 1 argument but got 2'/,
    'bless rejects one positional argument';
throws-like { Direct.bless(1, 2) }, X::AdHoc,
    message => /'Too many positionals passed; expected 1 argument but got 3'/,
    'bless counts all positional arguments';

class Forwarded {
    method new(*@args) { self.bless(|@args) }
}
throws-like { Forwarded.new(1) }, X::AdHoc,
    message => /'Too many positionals passed; expected 1 argument but got 2'/,
    'new forwarding to bless rejects a positional argument';

class Named {
    has $.x;
}
is Named.bless(:x(7)).x, 7, 'named attribute initialization still works';
is Named.bless(x => 8).x, 8, 'Pair spelling remains a named argument';

class DelegatedBless {
    method bless(*@args) { callsame }
}
throws-like { DelegatedBless.bless(1) }, X::AdHoc,
    message => /'Too many positionals passed; expected 1 argument but got 2'/,
    'a user bless deferring to Mu.bless checks the same signature';

class PositionalArray is Array {
    method new(*@values) { nextwith(|@values) }
    method recreate(*@values) { self.new(|@values) }
}
is PositionalArray.new(1).recreate(2, 3).elems, 2,
    'an Array subclass still defers to its positional native constructor';
