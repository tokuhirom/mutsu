use Test;

# `close` calls the method of a handle or a channel, and refuses anything else
# (#24348). The I/O routines count their positionals.

plan 14;

my $channel = Channel.new;
$channel.send(1);
close $channel;
is $channel.receive, 1, 'a closed channel still hands out what was sent';
is $channel.closed.status, Kept, 'close($channel) closed it';

my class Handle is IO::Handle {
    has $.closed = 0;
    method close { $!closed++; 'mine' }
}
my $handle = Handle.new;
is close($handle), 'mine', "close calls a subclass's own method";
is $handle.closed, 1, 'once';

sub message(&code) { try code(); $! ?? $!.message.lines[0] !! 'lived' }

my $five = 5;
my $unset;
is message({ close $five }),
    'Cannot resolve caller close(Int:D); none of these signatures matches:', 'an Int';
is message({ close $unset }),
    'Cannot resolve caller close(Any:U); none of these signatures matches:', 'an unset variable';
my $path = 'a'.IO;
is message({ close $path }),
    'Cannot resolve caller close(IO::Path:D); none of these signatures matches:', 'a path';
throws-like { close $five }, X::Multi::NoMatch, 'the exception of a failed dispatch';
is message({ close $five, 1 }),
    'Too many positionals passed; expected 1 argument but got 2', 'close of two';

is message({ copy $path, $path, 1 }),
    'Too many positionals passed; expected 2 arguments but got 3', 'copy of three';
is message({ mkdir $path, 0o777, 1 }),
    'Too many positionals passed; expected 1 or 2 arguments but got 3', 'mkdir of three';
is message({ open $path, 1 }),
    'Too many positionals passed; expected 1 argument but got 2', 'open of two';
is message({ slurp $five, 1 }),
    'Cannot resolve caller slurp(Int:D, Int:D); none of these signatures matches:', 'slurp of two';
is message({ dir $five, 1 }),
    'Cannot resolve caller dir(Int:D, Int:D); none of these signatures matches:', 'dir of two';
