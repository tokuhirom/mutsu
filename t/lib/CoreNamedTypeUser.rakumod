unit module CoreNamedTypeUser;

use CoreNamedType;

sub named(Cancellation :$cancel = Cancellation) is export { $cancel.^name }
sub positional(Order $order = Order) is export { $order.^name }

class Runner is export {
    method run(Cancellation $cancel = Cancellation) { $cancel.^name }
}
