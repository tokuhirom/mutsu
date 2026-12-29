use Test;
plan 13;

# The result of a store must name the very entry it just wrote (#24736).
my $calls = 0;
class Key { method Str { "k" ~ ++$calls } }
my $key = Key.new;
my %h;
my &store = { %h{$key} = 42 };
is store(), 42, 'a changing Str still returns the assigned value';
is $calls, 1, 'the key was converted once';
is %h<k1>, 42, 'the first spelling was stored';
is store(), 42, 'a new call evaluates the key afresh';
is $calls, 2, 'one conversion per call';
my %objects{Any};
my &by-object = { %objects{$key} = 7 };
is by-object(), 7, 'object hashes still use the object';
is $calls, 2, 'an object hash never calls Str';
my $warnings = 0;
{
    CONTROL { when CX::Warn { $warnings++; .resume } }
    my &undefined = { %h{Any} = 3 };
    is undefined(), 3, 'the undefined key names the stored entry';
}
is $warnings, 1, 'reading the result does not warn again';

my &local = { my %inner; %inner{$key} = 8 };
is local(), 8, 'a local hash returns the entry it stored';
is $calls, 3, 'the local store converts once';
my &type = { %h{Key} = 5 };
is type(), 5, 'a type object can define Str too';
is $calls, 4, 'the type object also converts once';
