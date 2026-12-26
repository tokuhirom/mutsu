use Test;

# The core roles that only declare a method (`Iterator` its `pull-one`) require
# it of the class that composes them, as a role's own `method m { ... }` does.

plan 25;

sub refused($code, $method, $class, $roles, $name) {
    my $message = '';
    { EVAL $code; CATCH { default { $message = .message } } }
    is $message,
        "Method '$method' must be implemented by $class because it is required by roles: $roles.",
        $name;
}

refused 'class F1 does Iterator { }', 'pull-one', 'F1', 'Iterator', 'Iterator';
refused 'class F2 { also does Iterator; }', 'pull-one', 'F2', 'Iterator', 'also does Iterator';
refused 'class F3 does PredictiveIterator { method pull-one { 1 } }',
    'count-only', 'F3', 'PredictiveIterator', 'PredictiveIterator';
refused 'class F4 does Awaitable { }', 'get-await-handle', 'F4', 'Awaitable', 'Awaitable';
refused 'class F5 does Encoding { method name { 1 }; method decoder { 1 } }',
    'encoder', 'F5', 'Encoding', 'Encoding';
refused 'class F6 does Encoding::Encoder { }', 'encode-chars', 'F6', 'Encoding::Encoder',
    'Encoding::Encoder';
refused 'class F7 does Encoding::Decoder { }', 'add-bytes', 'F7', 'Encoding::Decoder',
    'the first of several is named';
refused 'role R8 does Iterator { }; class F8 does R8 { }', 'pull-one', 'F8', 'R8',
    'through a role of the program';
refused 'role R9 { method z {...} }; role S9 does R9 { method b {...} }; class F9 does S9 { }',
    'b', 'F9', 'S9', "a role's own requirement is named before an inherited one";
refused 'class F10 does Iterator { method !pull-one { 1 } }', 'pull-one', 'F10', 'Iterator',
    'a private method does not count';
refused 'class F11 does Iterator { has $!i handles * }', 'pull-one', 'F11', 'Iterator',
    'nor does a wildcard delegation';
refused 'class F12 does Iterator { method FALLBACK($n) { 1 } }', 'pull-one', 'F12', 'Iterator',
    'nor a FALLBACK';
refused 'my $x = 5 but Iterator', 'pull-one', 'Int+{Iterator}', 'Iterator', 'a mixin';
refused 'class F14 { }; F14.new does Iterator', 'pull-one', 'F14+{Iterator}', 'Iterator',
    'a mixin into an object';
refused 'Iterator.new', 'pull-one', 'Iterator', 'Iterator', 'the role made into a class';

sub accepted($code, $name) { lives-ok { EVAL $code }, $name }

accepted 'class G1 does Iterator { method pull-one { 1 } }', 'the method';
accepted 'class G2 does Iterator { has $.pull-one }', 'an accessor';
accepted 'class G3 does Iterator { has $!i handles <pull-one> }', 'a named delegation';
accepted 'class A4 { method pull-one { 1 } }; class G4 is A4 does Iterator { }', 'inherited';
accepted 'role R5 { method pull-one { 1 } }; class G5 does R5 does Iterator { }', 'from another role';
accepted 'role R6 does Iterator { }', 'a role need not implement it';
accepted 'class G7 is Promise does Awaitable { }', 'a core parent that does the role';

# A built-in iterator is of the type `Iterator`, and is not one of these.
{
    class Counter does Iterator {
        has $!i = 0;
        method pull-one { $!i++ < 3 ?? $!i !! IterationEnd }
    }
    my $builtin = (7, 8, 9).iterator;
    is $builtin.pull-one, 7, 'pull-one of a built-in iterator';
    is-deeply Seq.new($builtin).List, (8, 9), 'a Seq over it';
    is-deeply Seq.new(Counter.new).List, (1, 2, 3), 'a Seq over an iterator of the program';
}
