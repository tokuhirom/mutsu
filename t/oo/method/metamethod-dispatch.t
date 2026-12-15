use v6;
use Test;

# The VM passes the receiver as the first positional argument and binds
# the receiver's HOW to self when it invokes a declared caret method.

plan 8;

class Base {
    method ^describe(Mu \type) {
        "I am {type.^name}";
    }
}

is Base.^describe, 'I am Base', 'metamethod called on the declaring type object';

class Derived is Base {}

is Derived.^describe, 'I am Derived', 'inherited metamethod sees the calling subtype';

class WithArgs {
    method ^combine(Mu \type, *@rest) {
        "{type.^name}: " ~ @rest.join(',');
    }
}

is WithArgs.^combine(1, 2, 3), 'WithArgs: 1,2,3',
    'metamethod receives extra positional args after the type object';

my $inst = WithArgs.new;
is $inst.^combine('a', 'b'), 'WithArgs: a,b',
    'metamethod is callable through an instance, not just the type object';

class Counter {
    my $calls = 0;
    method ^bump(Mu \type) {
        $calls++;
        $calls;
    }
}

is Counter.^bump, 1, 'metamethod body executes (first call)';
is Counter.^bump, 2, 'metamethod body executes and retains state (second call)';

class WithHOW {
    method ^bound-to-how(Mu \type) {
        self =:= type.HOW;
    }
}

ok WithHOW.^bound-to-how, 'an expression receiver binds the HOW as self';
my $with-how = WithHOW.new;
ok $with-how.^bound-to-how, 'a variable receiver binds the HOW as self';

done-testing;
