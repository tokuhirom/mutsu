use Test;

# A name that names no encoding is refused where the encoding is set (#23623).

plan 18;

my $file = $*TMPDIR.add("mutsu-unknown-encoding-$*PID.txt");
$file.spurt("a\n");
LEAVE $file.unlink;

throws-like { $file.open(:enc<nope>) }, X::Encoding::Unknown, 'IO::Path.open';
throws-like { open($file, :enc<nope>) }, X::Encoding::Unknown, 'open';
throws-like { slurp($file, :enc<nope>) }, X::AdHoc, message => /nope/, 'slurp';
throws-like { my $h = $file.open; LEAVE $h.close; $h.encoding('nope') },
    X::Encoding::Unknown, '.encoding of an open handle';
throws-like { Proc::Async.new('true', :enc<nope>) }, X::Encoding::Unknown, 'Proc::Async.new';

for <out err in merge> -> $pipe {
    throws-like { run('cat', '/dev/null', |($pipe => True), :enc<nope>) },
        X::Encoding::Unknown, "run with :$pipe";
}
throws-like { shell('true', :out, :enc<nope>) }, X::Encoding::Unknown, 'shell with :out';
lives-ok { run('true', :enc<nope>) }, 'run without a pipe does not look at it';

for <latin1 iso-8859-1 ascii utf-8 utf8 utf8-c8 windows-1252> -> $enc {
    lives-ok { $file.open(:$enc).close }, "$enc is known" if $enc ne 'utf-8';
}

{
    my $out = run('printf', 'a\377', :out, :bin).out;
    is $out.encoding('latin1'), 'iso-8859-1', 'a binary pipe is given an encoding';
}
