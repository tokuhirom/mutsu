use Test;

# Assigning to an object called as a routine runs its `CALL-ME` and writes
# through the container an `is rw` one returns (Hash::MultiValue's
# `%mv('key') = 1, 2` returns a Proxy).

plan 4;

class C does Associative {
    has %.h;
    method CALL-ME($key) is rw {
        my $self = self;
        Proxy.new(
            FETCH => method () { $self.h{$key} },
            STORE => method (*@new) { $self.h{$key} = @new.join(",") },
        )
    }
}

my %t := C.new;
%t('b') = 8, 9;
is %t('b'), '8,9', 'list assignment through a %-bound object';

my $c = C.new;
$c('x') = 1;
is $c('x'), '1', 'item assignment through a $-held object';

class D {
    has $.v is rw = 0;
    method CALL-ME() is rw { $!v }
}
my $d = D.new;
$d() = 42;
is $d.v, 42, 'an is rw CALL-ME returning an attribute';

class E { method CALL-ME() { 5 } }
my $e = E.new;
throws-like { $e() = 1 }, X::Assignment::RO, 'a CALL-ME that is not rw refuses';
