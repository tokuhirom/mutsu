use v6;
use Test;

# The signature behind the colon of `&c:(Int --> Str)`: introspection, and what
# a refused argument is told.

plan 16;

sub constraint($signature) { $signature.params[0].signature_constraint }

is constraint(:(&c:(Int --> Str))).raku, ':(Int $ --> Str)', 'with a return type';
is constraint(:(&c:(Int --> Str))).gist, '(Int --> Str)', 'its gist';
is constraint(:(&c:(Int $x))).raku, ':(Int $x)', 'with a named variable';
is constraint(:(&c:())).raku, ':()', 'an empty one';
nok constraint(:(&c)).defined, 'none on a plain callable parameter';
nok constraint(:($x ($a, $b))).defined, 'a sub-signature is not a constraint';

sub refusal(&code) { try code(); $!.message }
sub wants-str(&c:(Int --> Str)) { 1 }
sub wants-int(&c:(Int)) { 1 }
sub wants-nothing(&c:()) { 1 }
my $text = "Signature constraint check failed in binding to parameter '&c'; ";

is refusal({ wants-str(sub (Str $x) { }) }),
    $text ~ 'expected :(Int $ --> Str) but got :(Str $x)', 'the expected return type';
is refusal({ wants-int(sub (Str $x --> Int) { 1 }) }),
    $text ~ 'expected :(Int $) but got :(Str $x --> Int)', 'the return type of the argument';
is refusal({ wants-nothing(-> $x { }) }),
    $text ~ 'expected :() but got :($x)', 'the parameters of a pointy block';
is refusal({ (-> &c:(Int --> Str) { })(sub (Str $x) { }) }),
    $text ~ 'expected :(Int $ --> Str) but got :(Str $x)', 'a parameter of a pointy block';

try wants-str(sub (Str $x) { });
isa-ok $!.expected, Signature, '.expected is a Signature';
isa-ok $!.got, Signature, '.got is a Signature';
is $!.got.raku, ':(Str $x)', 'that of the argument';

is wants-str(sub (Int $x --> Str) { '' }), 1, 'a matching argument';

# Behind a named parameter it constrains nothing.
sub named(:&c:(Int)) { c('a') }
is named(c => -> Str $x { $x }), 'a', 'a named parameter takes any callable';
is :(:&c:(Int)).raku, ':(:&c)', 'and does not show the signature';
