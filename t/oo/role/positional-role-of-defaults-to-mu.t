use Test;

# A class doing a bare `Positional` / `Associative` answers `.of` with `Mu`
# (the roles' value parameter defaults to `Mu`) and `.keyof` with `Str(Any)`.
# NativeCall's `validnctype` calls `.of` on a `CPointer` class that does one
# of them (LibGit2's `Git::Config is repr('CPointer') does Associative`).

plan 7;

class L does Positional { }
class A does Associative { }

is L.of.^name, 'Mu', 'Positional: .of on the type object';
is L.new.of.^name, 'Mu', 'Positional: .of on an instance';
is A.of.^name, 'Mu', 'Associative: .of';
is A.keyof.^name, 'Str(Any)', 'Associative: .keyof';

class LI does Positional[Int] { }
is LI.of.^name, 'Int', 'a parameterized composition still names its type';

class Own does Positional { method of { Str } }
is Own.of.^name, 'Str', "the class's own method wins";

class Sub is L { }
is Sub.of.^name, 'Mu', 'a subclass inherits it';
