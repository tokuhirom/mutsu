use Test;

# What an IO::Handle answers when it is closed, was never opened, is in binary
# mode, or is open the wrong way round (#24160).

my $file = $*TMPDIR.add("mutsu-io-handle-state-$*PID");
$file.spurt("ab\ncd\nef");
my $out = $*TMPDIR.add("mutsu-io-handle-state-out-$*PID");
END { try .unlink for $file, $out }

sub error(&code) {
    my $value = try code;
    my $ex = $value ~~ Failure ?? $value.exception !! $!;
    $value.so if $value ~~ Failure;
    $ex ?? ($ex.^name, $ex.message) !! ('no error', $value.raku);
}

my %text =
    get => *.get, getc => *.getc, readchars => *.readchars, lines => *.lines,
    words => *.words, comb => *.comb, split => *.split("a"), say => *.say("x"),
    put => *.put("x"), print => *.print("x"), print-nl => *.print-nl;

subtest 'a closed handle' => {
    for %text.sort {
        my $h = $file.open;
        $h.close;
        is-deeply error({ .value.($h) }), ('X::IO::Closed', "Cannot do '{.key}' on a closed handle"), .key;
    }
    my $h = $file.open;
    $h.close;
    is error({ $h.printf("x") })[1], "Cannot do 'print' on a closed handle", 'printf prints';
    is error({ $h.spurt("x") })[1], "Cannot do 'print' on a closed handle", 'and so does spurt';
    is-deeply $h.eof, True, '.eof';
    is-deeply error({ $h.flush }),
        ('X::IO::Flush', 'Cannot flush handle: File handle not open, so cannot flush'), '.flush';
    is error({ $h.native-descriptor })[1],
        'File handle not open, so cannot get native descriptor', '.native-descriptor';
    is error({ get $h })[1], "Cannot do 'get' on a closed handle", 'the sub get';
    is error({ lines $h })[1], "Cannot do 'lines' on a closed handle", 'the sub lines';
    is error({ words $h })[1], "Cannot do 'words' on a closed handle", 'the sub words';
}

subtest 'a handle that was never opened' => {
    for %text.sort {
        is-deeply error({ .value.(IO::Handle.new) }),
            ('X::IO::Closed', "Cannot do '{.key}' on a closed handle"), .key;
    }
    is-deeply IO::Handle.new.eof, True, '.eof';
    is-deeply IO::Handle.new.out-buffer, 0, '.out-buffer';
    is error({ IO::Handle.new.flush })[0], 'X::IO::Flush', '.flush';
    my class Mine is IO::Handle { }
    is error({ Mine.new.get })[1], "Cannot do 'get' on a closed handle", 'a subclass';
}

subtest 'a handle in binary mode' => {
    for %text.sort {
        my $h = $out.open(:w, :bin);
        is-deeply error({ .value.($h) }),
            ('X::IO::BinaryMode', "Cannot do '{.key}' on a handle in binary mode"), .key;
        $h.close;
    }
    my $h = $file.open;
    $h.encoding(Nil);
    is error({ $h.get })[1], "Cannot do 'get' on a handle in binary mode", '.encoding(Nil)';
    is-deeply $h.read(2), Buf[uint8].new(97, 98), '.read reads it';
    $h.close;
}

subtest 'a handle open the other way' => {
    my $h = $file.open;
    is error({ $h.say("x") })[1], 'Failed to write 2 bytes to filehandle: Bad file descriptor', 'say';
    is error({ $h.write(Buf.new(1)) })[1], 'Failed to write 1 bytes to filehandle: Bad file descriptor', 'write';
    is-deeply $h.print(""), True, 'writing nothing';
    is-deeply error({ $h.lock }), ('X::IO::Lock',
        'Could not obtain blocking, exclusive lock: Cannot create a non-shared lock on a read-only filehandle'),
        'lock';
    $h.close;
    my $w = $out.open(:w);
    is error({ $w.get })[1], 'Reading from filehandle failed: Bad file descriptor', 'get';
    is error({ $w.slurp })[1], 'Reading from filehandle failed: Bad file descriptor', 'slurp';
    is error({ $w.lock(:shared, :non-blocking) })[1],
        'Could not obtain non-blocking, shared lock: Cannot create a shared lock on a write-only filehandle',
        'lock(:shared)';
    $w.close;
}

subtest 'read' => {
    my $h = $file.open;
    is-deeply $h.read(0), Buf[uint8].new, 'no bytes';
    is-deeply $h.read("2"), Buf[uint8].new(97, 98), 'a count given as a string';
    is error({ $h.read(-1) })[1], 'Out of range: attempted to read -1 bytes from decoder', 'a negative count';
    is-deeply $h.seek(3), True, 'seek answers True';
    is $h.Supply.list.join, "cd\nef", 'Supply starts at the position of the handle';
    $h.close;
    $out.spurt("x" x 100_000);
    my $big = $out.open;
    is-deeply ($big.read.elems, $big.read.elems), (65536, 34464), 'the default count';
    $big.close;
}

subtest 'gist and raku' => {
    my $h = $file.open;
    my $path = $file.raku;
    is $h.gist, "IO::Handle<\"$file\".IO>(opened)", 'gist';
    is $h.raku, "IO::Handle.new(path => $path, chomp => Bool::True, nl-in => \$(\"\\n\", \"\\r\\n\"), "
        ~ 'nl-out => "\n", encoding => "utf8")', 'raku';
    $h.close;
    is $h.gist, "IO::Handle<\"$file\".IO>(closed)", 'gist of a closed handle';
    is IO::Handle.new.raku, 'IO::Handle.new(path => IO, chomp => Bool::True, nl-in => $("\n", "\r\n"), '
        ~ 'nl-out => "\n", encoding => "utf8")', 'raku of a handle without a path';
    is $*OUT.gist, 'IO::Handle<IO::Special.new("<STDOUT>")>(opened)', 'a standard handle';
    is $*IN.encoding, 'utf8', 'its encoding';
}

subtest 'IO::CatHandle' => {
    my $cat = IO::CatHandle.new($file);
    is error({ $cat.say("x") })[1], "Cannot do 'say' on a closed handle", 'say';
    is error({ $cat.say })[0], 'X::NYI', 'say without an argument';
    is-deeply $cat.seek(1), True, 'seek';
    is $cat.nl-out, "\n", 'nl-out';
    is error({ IO::CatHandle.new($file, :bin).get })[1],
        "Cannot do 'get' on a handle in binary mode", ':bin';
}

subtest 'a pipe opened for reading' => {
    my $pipe = run($*EXECUTABLE, '-e', 'print "ab\n"', :out).out;
    is error({ $pipe.say("x") })[1], 'This pipe was opened for reading, not writing', 'say';
    is-deeply $pipe.t, False, 't';
    is $pipe.nl-out, "\n", 'nl-out';
    is $pipe.slurp(:close), "ab\n", 'still reads';
}

subtest 'errors around them' => {
    is error({ $file.open(:mode<nosuch>) })[1], "Unknown mode 'nosuch'", 'an unknown mode';
    is-deeply error({ IO::Handle.get })[0], 'X::Parameter::InvalidConcreteness', 'get on the type object';
    is error({ IO::Handle.lines })[0], 'X::Multi::NoMatch', 'lines on the type object';
    is-deeply error({ "a\0b".IO }),
        ('X::IO::Null', 'Cannot use null character (U+0000) as part of the path'), 'a null in a path';
    is error({ indir "nosuch-$*PID", { 1 } })[1],
        "Failed to change the working directory to 'nosuch-$*PID': does not exist", 'indir names the path as given';
    is error({ "nosuch-$*PID".IO.user })[0], 'X::IO::DoesNotExist', 'IO::Path.user';
    is-deeply $file.user, +$*USER, 'the owner of a file';
}

subtest 'round to a multiple of zero, and srand' => {
    is-deeply error({ 5.round(0) }), ('X::Numeric::DivideByZero',
        'Attempt to divide by zero when calling .floor on Rational'), 'an Int';
    is error({ 5e0.round(0) })[1], 'Attempt to divide 5 by zero using /', 'a Num';
    is error({ round(5.5, 0e0) })[1], 'Attempt to divide 5.5 by zero using /', 'the sub';
    is-deeply srand(5), 5, 'srand answers the seed';
}

done-testing;
