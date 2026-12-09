use Test;

# `$obj.method = $value` for a built-in `rw` method goes through the lvalue
# rows (ADR-11276 §9.239): `Failure.handled`, `IO::Handle`'s `nl-in`,
# `nl-out`, `chomp`, `out-buffer`, and a user `IO::Handle` subclass's
# attribute-backed `nl-out`/`chomp`.

plan 11;

my $dir = $*TMPDIR.add("mutsu-lvalue-rows-$*PID");
$dir.mkdir;
my $file = $dir.add('out.txt');

{
    my $f = Failure.new('x');
    $f.handled = True;
    ok $f.handled, 'Failure.handled = True';
    my $n = 'handled';
    my $g = Failure.new('y');
    $g."$n"() = True;
    ok $g.handled, 'a dynamic name';
}

{
    my $h = open $file, :w;
    $h.nl-out = '!';
    $h.say('a');
    $h.chomp = False;
    nok $h.chomp, 'chomp = False on an open handle';
    $h.out-buffer = 0;
    is $h.out-buffer, 0, 'out-buffer = 0';
    $h.close;
    is $file.slurp, 'a!', 'nl-out = "!" ends the line';
}

{
    my $r = open $file;
    $r.nl-in = '!';
    is $r.lines.list, ('a',), 'nl-in = "!" splits on it';
    $r.close;
}

{
    my $w = open $file, :w;
    my $m = 'nl-out';
    $w."$m"() = '#';
    $w.say('q');
    $w.close;
    is $file.slurp, 'q#', 'nl-out through a dynamic name';
}

{
    my $r = open $file;
    $r.chomp = False;
    is $r.get, 'q#', 'chomp = False keeps the line ending';
    $r.close;
}

class Collect is IO::Handle {
    has @.got;
    submethod TWEAK { self.encoding: 'utf8' }
    method WRITE(Blob:D \data) { @!got.push: data.decode; True }
}

{
    my $c = Collect.new;
    $c.nl-out = '|';
    $c.print-nl;
    is $c.got.join, '|', 'a subclass keeps nl-out in its attribute';
    $c.chomp = False;
    nok $c.chomp, 'a subclass keeps chomp in its attribute';
}

class OwnChomp is IO::Handle {
    has $.c is rw = 'own';
    method chomp() is rw { $!c }
}
{
    my $o = OwnChomp.new;
    $o.chomp = 'set';
    is $o.c, 'set', 'a subclass declaring its own rw chomp keeps it';
}

$file.unlink;
$dir.rmdir;
