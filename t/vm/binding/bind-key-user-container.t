use Test;

# `%obj<k> := $var` on a user Associative passes the variable's container to
# `BIND-KEY($k, $v is rw)`, so a later write to `$var` shows through the object
# (Hash::MultiValue, found by the REA-only ecosystem sweep). Same for
# `BIND-POS`.

plan 4;

class H does Associative {
    has %!s;
    method BIND-KEY($k, $v is rw) { %!s{$k} := $v }
    method AT-KEY($k) { %!s{$k} }
}
my %t := H.new;
my $a = 10;
%t<x> := $a;
$a = 11;
is %t<x>, 11, 'BIND-KEY receives the container';
my $d = 5;
%t<y> := $d;
is %t<y>, 5, 'a second key binds its own variable';

class P does Positional {
    has @!s;
    method BIND-POS($i, $v is rw) { @!s[$i] := $v }
    method AT-POS($i) { @!s[$i] }
}
my @p := P.new;
my $b = 1;
@p[0] := $b;
$b = 2;
is @p[0], 2, 'BIND-POS receives the container';

my %h;
my $c = 3;
%h<k> := $c;
$c = 4;
is %h<k>, 4, 'a plain hash element bind is unchanged';
