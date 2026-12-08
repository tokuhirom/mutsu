use v6;
use Test;

plan 8;

my $file = $*TMPDIR.add("mutsu-instance-row-dispatch-{$*PID}");
LEAVE $file.unlink;

ok $file.spurt("first\nsecond\n"), 'IO::Path.spurt creates the file';
is $file.slurp, "first\nsecond\n", 'IO::Path.slurp reads its contents';
is-deeply $file.slurp(:bin).list,
    "first\nsecond\n".encode.list, 'a named argument reaches the native row';

my $handle = $file.open;
is $handle.path, $file, 'comparison of paths uses their native Str row';
is $handle.Str, $file.Str, 'an open IO::Handle coerces through its path';
is $handle.get, 'first', 'the handle read advances its state';
$handle.close;

class UserPath is IO::Path {
    method Str { 'user override' }
}
my $user = UserPath.new($file.Str);
is $user.Str, 'user override', 'a subclass method takes priority over a native row';
is $user.slurp, "first\nsecond\n", 'a subclass inherits the other native methods';
