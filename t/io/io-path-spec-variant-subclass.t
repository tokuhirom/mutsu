use Test;

# A class can inherit from the IO::Path SPEC variants, and a subclass takes
# the variant's SPEC, as the variant itself does (#21196).

plan 10;

my $cwd = $*CWD.Str;

class PW is IO::Path::Win32 { has $.tag }
my $p = PW.new("C:\\foo\\bar.txt");
ok $p ~~ IO::Path::Win32, 'a subclass of IO::Path::Win32 is one';
is $p.^mro.map(*.^name).join(' '), 'PW IO::Path::Win32 IO::Path Cool Any Mu',
    'its MRO goes through the variant';
is $p.SPEC.^name, 'IO::Spec::Win32', 'it takes the Win32 SPEC';
is $p.basename, 'bar.txt', 'Win32 path methods work on it';
is $p.raku, qq[PW.new("C:\\\\foo\\\\bar.txt", :CWD("$cwd"))],
    '.raku omits the SPEC its class implies';
is $p.tag, Any, 'its own attribute is still there';

class PU is IO::Path::Unix { }
is PU.new("/a/b").SPEC.^name, 'IO::Spec::Unix', 'IO::Path::Unix subclass';
class PQ is IO::Path::QNX { }
is PQ.new("x").SPEC.^name, 'IO::Spec::QNX', 'IO::Path::QNX subclass';
class PC is IO::Path::Cygwin { }
is PC.new("x").SPEC.^name, 'IO::Spec::Cygwin', 'IO::Path::Cygwin subclass';
class PC2 is PC { }
is PC2.new("x").SPEC.^name, 'IO::Spec::Cygwin', 'a grandchild takes the nearest variant';
