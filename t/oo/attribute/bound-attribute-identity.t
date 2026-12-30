use Test;

# `=:=` of a variable and the attribute it is bound to.

plan 14;

class P {
    has $!v = 3;
    has Int $!t = 4;
    has $.pub is rw = 5;
    has int $!n = 6;
    has $!other = 3;
    method first       { my $z := $!v; $z =:= $!v }
    method reversed    { my $z := $!v; $!v =:= $z }
    method term        { my \z := $!v; z =:= $!v }
    method typed       { my $z := $!t; $z =:= $!t }
    method public      { my $z := $!pub; $z =:= $!pub }
    method in-branch   { my $z := $!v; if True { $z =:= $!v } }
    method in-closure  { my $z := $!v; { $z =:= $!v }() }
    method after-store { my $z := $!v; $z = 8; ($z =:= $!v) && $!v == 8 }
    method element     { my %h; %h<a> := $!v; %h<a> =:= $!v }
    method item        { my @a; @a[0] := $!v; $!v =:= @a[0] }
    method copy        { my $z = $!v; $z =:= $!v }
    method another     { my $z := $!v; $z =:= $!other }
    method native      { my $z := $!n; $z =:= $!n }
    method plain-item  { my @a = $!v; @a[0] =:= $!v }
}
ok P.new."$_"(), "bound to the attribute: $_"
    for <first reversed term typed public in-branch in-closure after-store element item>;
nok P.new."$_"(), "not the attribute: $_" for <copy another native plain-item>;
