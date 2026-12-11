use v6.d;
use Test;
use lib 't/lib';

plan 7;

is-deeply MY::_TAG-FLAG, Nil, 'a later tagged import is absent in the outer pad';
{
    use TaggedMyTerm :on;
    is-deeply MY::_TAG-FLAG, True, 'the tagged constant is in the importing pad';
}
is-deeply MY::_TAG-FLAG, Nil, 'leaving the importing pad hides the tagged constant';

my \outer-term = 9;
sub check-pad {
    my \t = 5;
    my class LocalType { }
    is MY::t, 5, 'the bare read finds a sigilless binding in the current pad';
    is-deeply MY::outer-term, Nil, 'the read does not search an outer pad';
    is-deeply MY::missing, Nil, 'an absent sigilless name yields Nil in 6.d';
    is MY::LocalType.^name, LocalType.^name, 'a lexical type is a valid term in the current pad';
}
check-pad;
