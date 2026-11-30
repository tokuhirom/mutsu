use Test;

plan 5;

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
