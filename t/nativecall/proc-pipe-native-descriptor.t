use Test;

plan 3;

# A `run :out` pipe answers `native-descriptor` with the real OS descriptor of
# its read end, so a caller can poll it itself (the epoll dist adds it to an
# epoll set). A `run :in` pipe has none in rakudo.

my $proc = run 'cat', :in, :out;
my $fd = $proc.out.native-descriptor;
isa-ok $fd, Int, 'an out pipe has an Int native-descriptor';
ok $fd > 2, '... that is not a standard stream';
throws-like { $proc.in.native-descriptor }, Exception,
    message => 'This pipe does not have an associated native descriptor',
    'an in pipe has none';
$proc.in.close;
$proc.out.close;
