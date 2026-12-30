use Test;

# The code of a pattern reads a sigilless name as the term it is, a name of
# the setting (`dd`, `e`) included (#25682).

plan 14;

{
    my @seen;
    my token x(\dd) { ab { @seen.push: dd } }
    ok "ab" ~~ /<x(5)>/, 'a rule with a sigilless parameter matches';
    is-deeply @seen, [5], 'its code reads the parameter, not the routine dd';
}

{
    my @seen;
    my token x(\e) { ab { @seen.push: e } }
    ok "ab" ~~ /<x(5)>/, 'a rule with a parameter \e matches';
    is-deeply @seen, [5], 'its code reads the parameter, not the constant e';
}

{
    my @seen;
    ok "ab" ~~ /:my \e = 6; ab { @seen.push: e }/, 'a pattern that declares \e matches';
    is-deeply @seen, [6], 'the code after :my \e reads it';
}

ok "ab" ~~ /:my \dd = 6; ab <?{ dd == 6 }>/, 'an assertion compares what :my \dd declares';

{
    my \e = "b";
    is ("ab" ~~ /a $(e)/).Str, "ab", '$(e) interpolates the \e around the pattern';
}

{
    my @seen;
    my token x($q) { ab { @seen.push: $q } }
    my \e = 4;
    ok "ab" ~~ /<x(e)>/, 'a rule called with \e matches';
    ok "ab" ~~ /<x(e + 1)>/, 'and with an expression of it';
    is-deeply @seen, [4, 5], 'the arguments are its value';
}

{
    my @seen;
    sub f(\e) { "ab" ~~ /:my $z = e; ab { @seen.push: $z }/ }
    f 3;
    is-deeply @seen, [3], 'a declaration of the pattern reads the parameter \e';
}

{
    my @seen;
    "ab" ~~ /ab { @seen.push: e }/;
    is-deeply @seen, [e], 'e is the constant where nothing declares it';
    is-approx e, 2.718281828459045, 'after all of the above too';
}
