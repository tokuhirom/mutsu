unit module CoreNamedDefault::User;
use CoreNamedDefault::Type;
sub named(Cancellation :$c = Cancellation) is export { $c.^name }
sub positional($x, Cancellation $c = Cancellation --> Cancellation) is export { $c }
class Holder is export {
    has Cancellation $.a = Cancellation.new;
    method m(Cancellation :$c = Cancellation) { $c.^name ~ $!a.v }
}
