use Test;

# `$obj.rw-meth.other = v` where `rw-meth` hands back a Proxy: the method
# call decontainerizes its invocant (FETCH), and the assignment goes through
# `.other` of the fetched value (HTTP::Headers' `$h.Content-Type.charset = ...`).

plan 7;

class H {
    has Str %.params;
    method param(Str:D $name --> Str) is rw {
        my $self = self;
        return-rw Proxy.new(
            FETCH => method ()     { $self.params{$name} },
            STORE => method ($new) { $self.params{$name} = $new },
        );
    }
    method charset(--> Str) is rw { return-rw self.param('charset') }
}

class Hs {
    has $.h = H.new;
    method ct is rw {
        my $h = $!h;
        return-rw Proxy.new(
            FETCH => method ()   { $h },
            STORE => method ($n) { die "not reached" },
        );
    }
}

my $hs = Hs.new;
is $hs.ct.charset, Str, 'read through the Proxy invocant';
$hs.ct.charset = 'UTF-8';
is $hs.ct.params<charset>, 'UTF-8', 'assignment through a method of a Proxy invocant';
$hs.ct.charset = Nil;
nok $hs.ct.params<charset>.defined, 'Nil assignment through a Proxy invocant';

role R { has $.x is rw }
class W {
    has $.r = (class { } ).new but R;
    method r-proxy is rw {
        my $r = $!r;
        return-rw Proxy.new(FETCH => method () { $r }, STORE => method ($n) { die });
    }
}
my $w = W.new;
$w.r-proxy.x = 42;
is $w.r.x, 42, 'rw attribute of a Proxy-fetched mixin';

# Nil into an element of an attribute container resets to the element type.
class T { has Str %.p; has @.a; has Int @.i }
my $t = T.new;
$t.p<y> = Nil;
is-deeply $t.p<y>, Str, 'Nil into a typed hash attribute element';
$t.a[0] = Nil;
is-deeply $t.a[0], Any, 'Nil into an untyped array attribute element';
$t.i[1] = Nil;
is-deeply $t.i[1], Int, 'Nil into a typed array attribute element';
