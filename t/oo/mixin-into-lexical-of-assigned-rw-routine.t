use Test;

# A routine that is `is rw` and called as the target of an assignment runs like
# any other: a closure called in its body changes the variable that the body goes
# on with.

plan 11;

my role Extra { method extra { 'extra' } }
my class Base {
    method mix(\r) { $.^mixin(r); self }
}
my class Broker {
    method by-raw($a is raw, $r) { self.by-copy($a, $r) }
    method by-copy($o is copy, $r) { $o.mix: $r }
    method direct($o, $r) { $o.mix($r) }
}
my %saw;

sub by-raw is rw { my $l = Base.new; (-> $x is rw { Broker.by-raw($x, Extra) })($l); %saw<by-raw> = $l.^name; my $z }
sub direct is rw { my $l = Base.new; (-> $x is rw { Broker.direct($x, Extra) })($l); %saw<direct> = $l.^name; my $z }
sub block is rw { my $l = Base.new; (-> $x is rw { $x.mix(Extra) })($l); %saw<block> = $l.^name; my $z }
sub read-only is rw { my $l = Base.new; (-> $x { $x.^mixin(Extra); 2 })($l); %saw<read-only> = $l.^name; my $z }
sub named is rw { my $l = Base.new; my &c = -> $x { $x.^mixin(Extra); 2 }; c($l); %saw<named> = $l.^name; my $z }
sub plain is rw { my $l = 1; (-> $x is rw { $x = 7; 2 })($l); %saw<plain> = $l; my $z }
sub alias is rw { my $l = Base.new; my $m = $l; $l.^mixin(Extra); %saw<alias> = $m.^name; my $z }

by-raw() = 4; direct() = 4; block() = 4; read-only() = 4; named() = 4; plain() = 4; alias() = 4;

is %saw{$_}, 'Base+{Extra}', "a mixin made by a closure: $_" for <by-raw direct block read-only named alias>;
is %saw<plain>, 7, 'an assignment made by a closure';

# Assigning to a `Proxy` that an rw method answers stores, and reads nothing.
{
    my @log;
    my class P {
        method plain is rw {
            Proxy.new: FETCH => -> $ { @log.push: 'fetch'; 1 }, STORE => -> $, \v { @log.push: "store {v}" }
        }
        method typed(--> Int) is rw {
            Proxy.new: FETCH => -> $ { @log.push: 'fetch'; 1 }, STORE => -> $, \v { @log.push: "store {v}" }
        }
    }
    P.plain = 3;
    is @log.join(' '), 'store 3', 'an assignment to the Proxy of an rw method';
    @log = ();
    my $r = P.typed;
    is $r, 1, 'a Proxy behind a return type is read';
    @log = ();
    lives-ok { P.typed = 4 }, 'an assignment behind a return type';
    is @log.grep('store 4').elems, 1, '... stores once';
}
