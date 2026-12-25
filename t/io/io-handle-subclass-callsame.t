use Test;

# `callsame` and friends in a subclass of a built-in class reach the method of
# the built-in class, not the subclass's own again (#23749).

plan 14;

my $file = $*TMPDIR.add("mutsu-subclass-callsame-$*PID");
$file.spurt("one\ntwo\n");
LEAVE $file.unlink;

class H is IO::Handle {
    method get { "<" ~ callsame() ~ ">" }
    method slurp(|c) { "x" ~ callsame() }
    method eof { "eof: " ~ callsame() }
    method Str { "s:" ~ callsame().chars }
}
sub handle { H.new(path => $file).open }
is handle.get, '<one>', 'IO::Handle.get';
class Lines is IO::Handle { method lines { callsame().map(*.uc) } }
is-deeply Lines.new(path => $file).open.lines.List, <ONE TWO>, 'lines';
is handle.slurp, "xone\ntwo\n", 'slurp';
is handle.eof, 'eof: False', 'eof';
is handle.Str, "s:{$file.Str.chars}", 'Str';

class Closing is IO::Handle { method close { "c" ~ callsame() } }
is Closing.new(path => $file).open.close, 'cTrue', 'callsame in close';
class ClosingNext is IO::Handle { method close { "c" ~ nextsame() } }
is ClosingNext.new(path => $file).open.close, True, 'nextsame';

class Printing is IO::Handle { method print(*@a) { callwith(|@a, "!") } }
{
    my $out = $*TMPDIR.add("mutsu-subclass-callsame-out-$*PID");
    LEAVE $out.unlink;
    my $h = Printing.new(path => $out).open(:w);
    is $h.print("a"), True, 'callwith';
    $h.close;
    is $out.slurp, 'a!', 'with the arguments it was given';
}

class Deeper is H { method get { "[" ~ callsame() ~ "]" } }
is Deeper.new(path => $file).open.get, '[<one>]', 'through two user classes';

class P is IO::Path {
    method slurp(|c) { "x" ~ callsame() }
    method e { "e: " ~ callsame() }
}
is P.new($file.Str).slurp, "xone\ntwo\n", 'IO::Path.slurp';
is P.new($file.Str).e, 'e: True', 'IO::Path.e';

class C is IO::CatHandle { method get { "<" ~ callsame() ~ ">" } }
my $cat = C.new($file, $file);
is $cat.get, '<one>', 'IO::CatHandle.get';
is $cat.get, '<two>', 'which goes on where it was';
