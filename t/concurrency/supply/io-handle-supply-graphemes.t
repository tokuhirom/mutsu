use Test;

# The Supply of a text handle counts characters as `.chars` does.

plan 6;

my $file = $*TMPDIR.add("supply-graphemes-{$*PID}");
LEAVE $file.unlink;

sub portions($handle, $size) {
    my @got;
    react { whenever $handle.Supply(:$size) { @got.push: $_ } }
    $handle.close;
    @got.List
}

for "e\x[323]\x[301]x", ("e\x[323]\x[301]", 'x'),
    "a\r\nb", ("a", "\n", "b"),
    "\x[1F468]\x[200D]\x[1F469]x\x[1F1EF]\x[1F1F5]y",
        ("\x[1F468]\x[200D]\x[1F469]", 'x', "\x[1F1EF]\x[1F1F5]", 'y')
-> $text, @want {
    $file.spurt($text);
    is-deeply portions($file.open(:!chomp), 1), @want, "a handle: @want.elems() portions";
    is-deeply portions(IO::CatHandle.new($file), 1), @want, "a cat handle: @want.elems() portions";
}
