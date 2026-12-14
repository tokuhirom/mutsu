use Test;

# A BEGIN (and an INIT) sees a package's :ver / :auth / :api adverbs (#22101).

plan 8;

class C:ver<1.2> { }
my $begin-ver = BEGIN C.^ver;
is ~$begin-ver, '1.2', 'BEGIN sees a class :ver';
is ~C.^ver, '1.2', 'run time sees it too';

class D:ver<1.2>:auth<zef:me>:api<2> { }
my $begin-auth = BEGIN D.^auth;
my $begin-api  = BEGIN D.^api;
is $begin-auth, 'zef:me', 'BEGIN sees :auth';
is ~$begin-api, '2', 'BEGIN sees :api';

my $init-ver;
INIT $init-ver = ~D.^ver;
is $init-ver, '1.2', 'INIT sees :ver';

my class L:ver<3> { }
my $begin-lver = BEGIN L.^ver;
is ~$begin-lver, '3', 'BEGIN sees a lexical class :ver';

{
    my class L:ver<4> { }
    my $inner = BEGIN L.^ver;
    is ~$inner, '4', 'BEGIN sees an inner lexical class :ver';
}

# A grammar with a token is not composed at parse time; its BEGIN runs in
# the unit's prologue, after the header's setters.
grammar G:ver<0.5> { token TOP { a } }
my $begin-gver = BEGIN G.^ver;
is ~$begin-gver, '0.5', 'BEGIN sees a grammar :ver';
