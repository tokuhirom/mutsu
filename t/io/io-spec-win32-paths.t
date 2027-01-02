use MONKEY;
use Test;
# Paths under an `IO::Spec::Win32` in $*SPEC and :SPEC (#26227).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say $*CWD.raku｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $p = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say $p.raku; say $p.absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say IO::Path.new('start', :CWD($*CWD.Str), SPEC => $*SPEC).absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); my $s = IO::Spec::Win32; say IO::Path.new('start', :CWD('C:\\picker'), SPEC => $s).absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say 'start'.IO.absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say 'start'.IO.raku｣,
    Q｢my $*SPEC = IO::Spec::Win32; say IO::Path.new('start', :CWD('C:\\picker')).absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; say IO::Path.new('start', :CWD('C:\\picker')).add('x').Str｣,
    Q｢my $*SPEC = IO::Spec::Win32; say IO::Path.new('C:\\picker').parent.Str｣,
    Q｢my $*SPEC = IO::Spec::Win32; say 'C:\\picker\\a'.IO.basename｣,
    Q｢my $*SPEC = IO::Spec::Win32; say 'C:\\picker\\a'.IO.is-absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; say $*SPEC.rel2abs('start', 'C:\\picker')｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say IO::Spec::Win32.rel2abs('start', $*CWD)｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say IO::Spec::Win32.rel2abs('start', $*CWD.Str)｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say $*CWD.add('start').Str; say $*CWD.absolute; say $*CWD.child('q').absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); sub f { IO::Path.new('start', :$*CWD, :$*SPEC).absolute }; say f｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); sub f { IO::Path.new('.', :$*CWD, :$*SPEC).absolute }; say f｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); await start { say 'start'.IO.absolute }｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say IO::Path.new('start').absolute｣,
    Q｢my $*SPEC = IO::Spec::Win32; my $*CWD = IO::Path.new('C:\\picker', :CWD('C:\\picker')); say IO::Path.new('C:\\picker\\start', :CWD($*CWD)).cleanup.Str｣,
);
my @expected = (
    "IO::Path.new(\"C:\\\\picker\", :SPEC(IO::Spec::Win32), :CWD(\"C:\\\\picker\"))\n",
    "IO::Path.new(\"C:\\\\picker\", :SPEC(IO::Spec::Win32), :CWD(\"C:\\\\picker\"))\nC:\\picker\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
    "IO::Path.new(\"start\", :SPEC(IO::Spec::Win32), :CWD(\"C:\\\\picker\"))\n",
    "C:\\picker\\start\n",
    "start\\x\n",
    "C:\\\n",
    "a\n",
    "True\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\nC:\\picker\nC:\\picker\\q\n",
    "C:\\picker\\start\n",
    "C:\\picker\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
    "C:\\picker\\start\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
