use Test;

# The numeric methods of a user `Cool` go through its own `.Numeric`.

plan 9;

class Neg is Cool { method Numeric { -4.5 } }
class Sub is Neg { }
class Own is Cool { method Numeric { 4 }; method abs { "own" } }
class Dies is Cool { method Numeric { die "nope" } }
role Nine { method Numeric { 9 } }
class Mixed is Cool does Nine { }

is Neg.new.abs, 4.5, '.abs';
is Neg.new.ceiling, -4, '.ceiling';
is Neg.new.round(1), -4, '.round with an argument';
is Sub.new.abs, 4.5, 'an inherited .Numeric';
is Mixed.new.sqrt, 3, 'a .Numeric from a role';
is Own.new.abs, "own", 'a method of its own wins';
is Own.new.sqrt, 2, 'and the others still use .Numeric';
is abs(Neg.new), 4.5, 'the sub form';
throws-like { Dies.new.abs }, X::AdHoc, message => 'nope',
    'an exception from .Numeric reaches the caller';
