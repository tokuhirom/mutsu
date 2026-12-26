use v6;
use Test;

# What a missing method, a method for instances only and a metamethod say of a
# subset, an enum and a module.

plan 26;

my subset Whole of Int;
my subset Word of Str;
my subset Any-one;
enum Num-ish <red green>;
enum Text-ish (short => "x");
enum Rat-ish (half => 0.5);

sub message(&code) { code(); CATCH { default { return .message.words.join(' ') } }; 'none' }

is message({ Whole.zork }), "No such method 'zork' for invocant of type 'Whole'",
    'a subset is named, without a tip';
is message({ Word.charz }), "No such method 'charz' for string ''", 'a subset of Str';
is message({ Any-one.zork }), "No such method 'zork' for invocant of type 'Any-one'",
    'a subset without a base';
is message({ Num-ish.zork }),
    "No such method 'zork' for invocant of type 'Num-ish'. Did you mean any of these: 'ord', 'sort'?",
    'an enum has the methods of Int';
is message({ red.zork }), message({ Num-ish.zork }), 'so has its value';
is message({ short.zork }),
    "No such method 'zork' for string 'x'. Did you mean any of these: 'ord', 'sort'?",
    'a value of an enum over strings is a string';
is message({ Text-ish.charz }),
    "No such method 'charz' for string ''. Did you mean any of these: 'chars', 'chr', 'chrs'?",
    'its type object is an empty one';
is message({ half.zork }),
    "No such method 'zork' for invocant of type 'Rat-ish'. Did you mean any of these: 'norm', 'ord', 'sort'?",
    'an enum over Rats';
like message({ Whole.abs }), /"not a type object of type 'Whole'"/, 'a method for instances';
like message({ Whole.chr }), /^ "Cannot resolve caller chr(Whole:U: )"/, 'a multi for instances';
nok Whole.?zork.defined, 'a .? call is quiet';

# Rakudo looks for a tip only for a type that has a place in a package.
my enum Hidden <blue>;
my class Private { method abd { } }
is message({ Hidden.zork }), "No such method 'zork' for invocant of type 'Hidden'", 'a `my enum`';
is message({ Private.new.abc }), "No such method 'abc' for invocant of type 'Private'",
    'a `my class`';
is message({ (anon class { method abd { } }).abc }).contains('Did you'), False,
    'a class without a name';

my module Shed { }
my package Box { }
for Shed, Box, Whole -> \type {
    is message({ type.^can("x") }), 'Too many positionals passed; expected 2 arguments but got 3',
        "{type.^name}.^can";
    is message({ type.^does(Any) }), 'Too many positionals passed; expected 2 arguments but got 3',
        "{type.^name}.^does";
}
is-deeply Shed.^compose, 1, 'a module composes to 1';
is-deeply (Whole.^isa(Int), Whole.^isa(Whole), Whole.^isa(Cool), Whole.^isa(Str)),
    (True, True, True, False), '.^isa of a subset asks its base';

like message({ spurt Str, "x" }), /^ "Cannot resolve caller spurt(IO::Path:U: Str:D, :enc(Str))"/,
    'spurt without a path';
like message({ slurp Str }), /^ "Cannot resolve caller slurp(IO::Path:U: :enc(Any))"/,
    'slurp without a path';
like message({ copy "x", Str }), /^ "Cannot resolve caller absolute(IO::Path:U: )"/,
    'copy without a destination';
is message({ my subset T of Whole; T.zork }), "No such method 'zork' for invocant of type 'T'",
    'a subset of a subset';
