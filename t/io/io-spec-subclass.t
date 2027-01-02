use MONKEY;
use Test;
# A class derived from an `IO::Spec` class answers its methods (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class W is IO::Spec::Win32 { }; say W.splitpath('C:\a\b').raku; say W.catdir("a", "b"); say W.basename('a\b'); say W.rootdir; say W.canonpath("a//b"); say W.is-absolute('\a'); say W.join("C:", "a", "b"); say W.rel2abs("a", 'C:\x')｣,
    Q｢my class W is IO::Spec::Unix { }; say W.splitpath('/a/b').raku; say W.catdir("a", "b"); say W.basename('a/b'); say W.rootdir; say W.canonpath("a//b"); say W.is-absolute('/a'); say W.join("C:", "a", "b"); say W.rel2abs("a", '/x')｣,
    Q｢my class W is IO::Spec::Win32 { method splitpath(Str() $path, :$nofile = False) { callsame } }; say W.splitpath('C:\a\b').raku｣,
    Q｢my class W is IO::Spec::Win32 { method splitpath(Str() $path) { callsame } }; say W.splitpath('C:\a\b').raku｣,
    Q｢my class W is IO::Spec::Win32 { method splitpath(|c) { nextsame } }; say W.splitpath('C:\a\b').raku｣,
    Q｢my class W is IO::Spec::Win32 { method splitpath(Str() $path, :$nofile = False) { return callsame unless $path.starts-with("X"); ("v", "d", "f") } }; say W.splitpath('C:\a\b').raku; say W.splitpath('Xa').raku; say W.catpath("C:", "\\a", "b")｣,
);
my @expected = (
    "(\"C:\", \"\\\\a\\\\\", \"b\")\na\\b\nb\n\\\na\\b\nTrue\nC:a\\b\nC:\\x\\a\n",
    "(\"\", \"/a/\", \"b\")\na/b\nb\n/\na/b\nTrue\na/b\n/x/a\n",
    "(\"C:\", \"\\\\a\\\\\", \"b\")\n",
    "(\"C:\", \"\\\\a\\\\\", \"b\")\n",
    "(\"C:\", \"\\\\a\\\\\", \"b\")\n",
    "(\"C:\", \"\\\\a\\\\\", \"b\")\n(\"v\", \"d\", \"f\")\nC:\\a\\b\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
