use Test;

# A type header precedes its body's BEGINs even in code that never runs.
# Each effect runs once at compile time (#23411).
plan 6;

my @seen;
BEGIN @seen = ();
multi trait_mod:<is>(Mu:U $type, :$record!) {
    @seen.push: $record ~~ Bool ?? $type.^name !! $record;
}

sub unused {
    BEGIN @seen.push: 'before';
    my class Local is record { BEGIN @seen.push: 'class body' }
    my role Part is record { BEGIN @seen.push: 'role body' }
    BEGIN @seen.push: 'after';
}

for ^2 {
    my class Repeated is record { BEGIN @seen.push: 'once' }
}

my $type = class :: is record('term') {
    BEGIN @seen.push: 'term body';
    method result { 42 }
};

{
    package Outer is record {
        BEGIN @seen.push: 'outer body';
        class Inner is record { BEGIN @seen.push: 'inner body' }
    }
    BEGIN @seen.push: 'after package';
}
BEGIN @seen.push: 'end';

{
    my class WithValue is record {
        my $x = BEGIN { @seen.push: 'value'; 7 };
        @seen.push: 'runtime';
        method result { $x }
    }
    BEGIN @seen.push: WithValue.result.defined ?? 'too early' !! 'uninitialized';
    BEGIN @seen.push: 'after value';
    is WithValue.result, 7, 'a value-form BEGIN still initializes the class lexical';
}

{
    package Container is record { class Child is record { } }
    BEGIN @seen.push: 'after child';
}

is $type.result, 42, 'the term still produces its class';
is @seen[0..5].join('|'), 'before|Local|class body|Part|role body|after',
    'the headers of lexical declarations precede their bodies';
is @seen[6..15].join('|'),
    'Repeated|once|term|term body|Outer|outer body|Outer::Inner|inner body|after package|end',
    'repeated code, a class expression and a nested package preserve source order';
is @seen[16..19].join('|'), 'WithValue|value|uninitialized|after value',
    'a BEGIN naming the class does not run its initializer';
is @seen[20..*].join('|'), 'Container|Container::Child|after child|runtime',
    'a nested header is a compile-time effect even without a BEGIN inside it';
