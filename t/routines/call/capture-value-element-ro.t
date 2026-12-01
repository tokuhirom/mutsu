use Test;

plan 8;

sub write-positional(|capture) { capture[0] = 3 }
my $value-bound := 5;
throws-like { write-positional($value-bound) }, X::Assignment::RO,
    'a value-bound positional capture element is read-only';
is $value-bound, 5, 'the value-bound source stays unchanged';

my $variable = 5;
lives-ok { write-positional($variable) }, 'a variable-backed capture element is writable';
is $variable, 3, 'the write reaches the caller variable';

throws-like { write-positional(5) }, X::Assignment::RO,
    'a literal positional capture element is read-only';

sub write-named(|capture) { capture<item> = 7 }
my $named-variable = 5;
lives-ok { write-named(:item($named-variable)) }, 'a variable-backed named capture element is writable';
is $named-variable, 7, 'the named write reaches the caller variable';
throws-like { write-named(:item(5)) }, X::Assignment::RO,
    'a literal named capture element is read-only';
