use Test;

# `class C { ... }` declares C for a later definition. A body with anything
# else beside the `...` is a body, and running it reaches the `...`.

my @cases =
    'class A1 { @said.push(2); ... }',          'Stub code executed', '2', 'a statement before it',
    'class A2 { ...; @said.push(2) }',          'Stub code executed', '',  'a statement after it',
    'class A3 { ... "later" }',                 'later',              '',  'a message',
    'class A4 { !!! "later" }',                 'later',              '',  '!!! with a message',
    'class A5 { has $.a; ... }',                'Stub code executed', '',  'an attribute',
    'class A6 { method m { }; ... }',           'Stub code executed', '',  'a method',
    'module A7 { @said.push(2); ... }',         'Stub code executed', '2', 'a module',
    'grammar A8 { token a { a }; ... }',        'Stub code executed', '',  'a grammar';

plan 2 * 8 + 4;

for @cases -> $code, $message, $said, $name {
    my @said;
    my $error = 'none';
    {
        EVAL $code;
        CATCH { default { $error = .^name ~ ': ' ~ .message } }
    }
    is $error, "X::StubCode: $message", $name;
    is @said.join, $said, "$name: what ran";
}

for <... B1 !!! B2 ??? B3> -> $yada, $class {
    throws-like "class $class \{ $yada \}", X::Package::Stubbed, "$yada alone is a stub";
}

class Later { ... }
class Later { method x { 1 } }
is Later.x, 1, 'a stub and its definition';
