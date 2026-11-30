use Test;

plan 4;

grammar DashSep {
    token TOP { <w(:sep<->)> }
    token w(:$sep) { \w+ $sep \w+ }
}
ok DashSep.parse('a-b'), 'an angle colonpair binds a hyphen to a subrule parameter';
nok DashSep.parse('a=b'), 'the subrule uses the supplied hyphen';

grammar EqualsSep {
    token TOP { <w(:sep<=>)> }
    token w(:$sep) { \w+ $sep \w+ }
}
ok EqualsSep.parse('a=b'), 'the fat-arrow-shaped colonpair value closes its angle pair';
nok EqualsSep.parse('a-b'), 'the equals separator remains distinct';
