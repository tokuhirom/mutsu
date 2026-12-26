use Test;

# `Nil` is a kind of `Cool`, so `is default(Nil)` fits a `Cool`, `Any` or `Mu`
# variable and attribute (#24432).

plan 22;

class D {
    has Any $.any is default(Nil);
    has Cool $.cool is default(Nil);
    has Mu $.mu is default(Nil);
    has Any $.set is rw is default(Nil) = 5;
}
my $d = D.new;
ok $d.any === Nil, 'an Any attribute starts as Nil';
ok $d.cool === Nil, 'a Cool attribute starts as Nil';
ok $d.mu === Nil, 'a Mu attribute starts as Nil';
is $d.set, 5, 'an initializer wins over the default';
$d.set = Nil;
ok $d.set === Nil, 'assigning Nil gives the default back';
is D.new(any => 3).any, 3, 'a named argument wins over the default';

my Any $any is default(Nil);
ok $any === Nil, 'an Any variable starts as Nil';
my Cool $cool is default(Nil);
ok $cool === Nil, 'a Cool variable starts as Nil';
$cool = 3;
is $cool, 3, 'it takes a value';
$cool = Nil;
ok $cool === Nil, 'and goes back to Nil';
my Mu $mu is default(Nil);
ok $mu === Nil, 'a Mu variable starts as Nil';

my Mu $three is default(3);
is $three, 3, 'a Mu variable starts as its default';
my Mu $written is default(3) = Mu;
ok $written =:= Mu || $written === Mu, 'a written Mu stays';
is (my Mu $e is default(5)), 5, 'the declaration as an expression has the default';
our Mu $pkg is default(6);
is $pkg, 6, 'an our variable starts as its default';
my Mu $plain;
ok $plain === Mu, 'a Mu variable without a default is Mu';

sub fresh { my Any $v is default(Nil); my $was = $v === Nil; $v = 4; $was }
ok fresh() && fresh(), 'every call has a new variable';
{ my Any $any; ok $any === Any, 'an inner variable of the name has no default' }

throws-like 'class :: { has Int $.a is default(Nil) }', X::TypeCheck::Attribute::Default,
    message => /'$!a'/, 'an Int attribute refuses Nil';
throws-like 'class :: { has Any:D $.a is default(Nil) }', X::TypeCheck::Attribute::Default,
    'a definite attribute refuses Nil';
throws-like 'class :: { has Int @.a is default(Nil) }', X::TypeCheck::Attribute::Default,
    message => /'@!a'/, 'an array of Int refuses Nil, and is named with its sigil';
throws-like 'my Int $a is default(Nil)', X::Parameter::Default::TypeCheck,
    'an Int variable refuses Nil';
