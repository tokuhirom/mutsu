# A socket's done completes the supply block that reads it

`supply { whenever $conn { ... } }` over an `IO::Socket::Async` connection
(or any other channel-backed source) never completed when the socket closed:
the receiver's `done` ran the inner `whenever`'s `LAST` phasers but did not
signal the owning supply's emitter, so the subscriber's `LAST` never ran and
its `react` waited forever. It now signals the emitter as a `Supplier`
source already did, and a `LAST` phaser that dies there quits the supply.

HTTP::Request::Supply runs every test twice, once over a file and once over a
socket; the socket half of `t/http-1.0.t` and `t/http-1.1.t` hung on this.
