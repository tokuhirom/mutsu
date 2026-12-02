# Fixture for t/modules/sigilless-relay-between-module-subs.t (#19897): a
# module's subs relay one sigilless parameter to each other, as Crane's
# `Crane.set` forwards its `\container`.

sub store-private(\c, $v) { c = $v }
sub kind-private(\c) { c.VAR.^name }

sub relay-private(\c, $v) is export { store-private(c, $v) }
sub relay-kind(\c) is export { kind-private(c) }

sub store-exported(\c, $v) is export { c = $v }
sub relay-exported(\c, $v) is export { store-exported(c, $v) }

sub relay-twice(\c, $v) is export { relay-private(c, $v) }

class Relay is export {
    method set(\c, $v) { set-it(c, $v) }
    sub set-it(\c, $v) { store-private(c, $v); c }
    # A named aggregate keeps the relay off the light paths (Crane.set).
    method set-at(\c, :@path!, :$value!) { set-at-it(c, :@path, :$value) }
    sub set-at-it(\c, :@path!, :$value!) { c = $value }
}
