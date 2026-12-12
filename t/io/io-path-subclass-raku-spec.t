use Test;

# `IO::Path.raku` omits `:SPEC` only when the class implies it (a SPEC-variant
# class such as IO::Path::Win32); every other class, a user subclass of
# IO::Path included, shows the instance's own SPEC (#21170).

plan 6;

my $cwd = $*CWD.Str;

class PA is IO::Path { has $.w }

is PA.new("foo").raku, qq[PA.new("foo", :SPEC(IO::Spec::Unix), :CWD("$cwd"))],
    'a user subclass of IO::Path shows its SPEC';
is PA.new("foo", :SPEC(IO::Spec::Win32)).raku,
    qq[PA.new("foo", :SPEC(IO::Spec::Win32), :CWD("$cwd"))],
    'the SPEC shown is the instance\'s own';
is IO::Path.new("foo", :SPEC(IO::Spec::Win32)).raku,
    qq[IO::Path.new("foo", :SPEC(IO::Spec::Win32), :CWD("$cwd"))],
    'a plain IO::Path shows a non-default SPEC';
is IO::Path::Win32.new("foo").raku, qq[IO::Path::Win32.new("foo", :CWD("$cwd"))],
    'a SPEC-variant class omits the SPEC its class implies';
is (IO::Path.new("foo") but role R {}).raku,
    qq[IO::Path+\{R\}.new("foo", :SPEC(IO::Spec::Unix), :CWD("$cwd"))],
    'a mixin keeps the SPEC';

my $p = PA.new("foo");
is $p.raku.EVAL.raku, $p.raku, 'the subclass .raku round-trips through EVAL';
