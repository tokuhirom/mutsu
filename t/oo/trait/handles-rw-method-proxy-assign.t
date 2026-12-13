use Test;

# Assigning to a call of a `handles`-forwarded method writes through what the
# delegate's `is rw` method returns, as calling the delegate directly does
# (Smack's `$response.header($field, :quiet) = $value`, forwarded to
# HTTP::Headers' `header`, which returns a Proxy).

plan 4;

class Store {
    has %.h;
    method slot($k, :$quiet) is rw {
        my $self = self;
        return-rw Proxy.new(
            FETCH => method ()   { $self.h{$k} },
            STORE => method ($v) { $self.h{$k} = $v },
        );
    }
}
class Holder { has Store $.store handles <slot> .= new; }

my $holder = Holder.new;
$holder.slot('a') = 1;
is-deeply $holder.store.h, %(a => 1), 'assignment through a forwarded rw method';
$holder.slot('b', :quiet) = 2;
is-deeply $holder.store.h, %(a => 1, b => 2), '...with a named argument';
is $holder.slot('a'), 1, 'reading through the forwarder';

my $direct = Store.new;
$direct.slot('c') = 3;
is-deeply $direct.h, %(c => 3), 'calling the delegate directly still works';
