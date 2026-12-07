use Test;

# Listening sockets are watched by the shared socket reactor, as Rakudo's event
# loop watches them (#12968): opening more listeners adds no threads, every
# listener still accepts, and a closed one frees its port.

plan 15;

my $task-dir = '/proc/self/task'.IO;
# The shared reactor is named `sock-conn`; the old per-listener service
# threads were named `sock-async`. A newly spawned pool worker can briefly
# inherit its creator's `sock-conn` OS name before Rust names the child, so
# counting every `sock-` task would confuse scheduler growth with listeners.
# Every listener completes a handshake before either sample, so a dedicated
# listener service thread has started and acquired its `sock-async` name.
sub socket-thread-count($prefix) {
    $task-dir.dir.grep({ ((try .add('comm').slurp.chomp) // '').starts-with($prefix) }).elems
}

sub fetch($port) {
    # A synchronous client adds no transient async-connect service thread to
    # the process whose listening service threads we are measuring.
    my $c = IO::Socket::INET.new(host => '127.0.0.1', port => $port);
    my $got = $c.get;
    $c.close;
    $got ~ "\n"
}

my @taps;
my @ports;
for ^2 {
    my $tap = IO::Socket::Async.listen('127.0.0.1', 0).tap: -> $conn { $conn.print("ok\n"); $conn.close };
    @taps.push: $tap;
    @ports.push: await $tap.socket-port;
    is fetch(@ports[*-1]), "ok\n", 'a warmup listener completes its handshake';
}
my $before = $task-dir.d ?? socket-thread-count('sock-async') !! 0;
if $task-dir.d {
    ok socket-thread-count('sock-conn') >= 1, 'a shared socket reactor serves the warm listeners';
    is $before, 0, 'warm listeners create no dedicated service threads';
}
else {
    skip 'no /proc/self/task to count threads' for ^2;
}
for ^6 {
    my $tap = IO::Socket::Async.listen('127.0.0.1', 0).tap: -> $conn { $conn.print("ok\n"); $conn.close };
    @taps.push: $tap;
    @ports.push: await $tap.socket-port;
    is fetch(@ports[*-1]), "ok\n", 'an additional listener completes its handshake';
}
if $task-dir.d {
    is socket-thread-count('sock-async'), $before, 'six more listeners add no dedicated service threads';
}
else {
    skip 'no /proc/self/task to count threads';
}

is fetch(@ports[0]), "ok\n", 'the first listener accepts';
is fetch(@ports[*-1]), "ok\n", 'the last listener accepts';

my $closed-port = @ports[*-1];
@taps[*-1].close;
my $refused = False;
try {
    await IO::Socket::Async.connect('127.0.0.1', $closed-port);
    CATCH { default { $refused = True } }
}
ok $refused, 'a closed listener no longer accepts';
is fetch(@ports[1]), "ok\n", 'the other listeners keep accepting';
