use Test;

# A custom IO::Handle's WRITE / READ / EOF protocol methods run through the
# compiled method resolver (#20195): inherited and multi candidates, and the
# Str methods (`words`) the handle's read text is handed to.

plan 5;

class Base is IO::Handle {
    has @.out;
    has Blob $.in = "alpha beta\ngamma\n".encode;
    submethod TWEAK { self.encoding: 'utf8' }
    multi method WRITE(IO::Handle:D: Blob:D \data --> Bool:D) { @!out.push: data.decode; True }
    method READ(IO::Handle:D: Int:D \bytes --> Buf:D) {
        my $n = min(bytes, $!in.elems);
        my $chunk = $!in.subbuf(0, $n);
        $!in = $!in.subbuf($n);
        Buf.new($chunk)
    }
    method EOF(IO::Handle:D: --> Bool:D) { $!in.elems == 0 }
}
class Child is Base { }

my $h = Child.new;
$h.print('x');
$h.say('y');
is $h.out.join, "xy\n", 'print and say reach an inherited multi WRITE';
is $h.get, 'alpha beta', 'get reads through the inherited READ';
is $h.get, 'gamma', 'and the next line';
ok $h.eof, 'eof asks the inherited EOF';

my $w = Child.new;
is $w.words.join(','), 'alpha,beta,gamma', 'words splits the text READ supplied';
