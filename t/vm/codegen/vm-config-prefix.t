use Test;

plan 4;

# `$*VM.config<prefix>` and `$*VM.prefix` are the install prefix, the
# directory above the executable's `bin/` (TinyCC::Resources::Win64 joins
# `bin/libtcc.dll` onto it at load time).
my $prefix = $*VM.config<prefix>;
isa-ok $prefix, Str, 'config<prefix> is a Str';
is $*VM.prefix, $prefix, '$*VM.prefix agrees with config<prefix>';
is $prefix.IO, $*EXECUTABLE.parent.parent, 'it is the directory above the executable';
isa-ok $prefix.IO.child('bin/libtcc.dll'), IO::Path, 'paths join onto it';
