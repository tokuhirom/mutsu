use Test;

# What the flags and modes of `open` do to a file that exists or does not,
# and the settings of a handle that is not open yet.

plan 33;

my $dir = $*TMPDIR.add("mutsu-open-modes-$*PID-{1e9.rand.Int}");
$dir.mkdir;
END { if $dir.defined { .unlink for $dir.dir; $dir.rmdir } }
my $n = 0;

sub after(|c) {
    my $f = $dir.add("f{$n++}");
    $f.spurt('0123456789');
    my $h = $f.open(|c);
    $h.print('ab');
    $h.close;
    $f.slurp
}
is after(:w), 'ab', ':w empties the file';
is after(:w, :create), 'ab', '... with :create too';
is after(:mode<wo>), 'ab23456789', ':mode<wo> writes over it';
is after(:mode<wo>, :create), 'ab23456789', '... with :create too';
is after(:mode<wo>, :create, :truncate), 'ab', ':truncate empties it';
is after(:rw), 'ab23456789', ':rw writes over it';
is after(:rw, :truncate), 'ab', '... :truncate empties it';
is after(:a), '0123456789ab', ':a appends';
is after(:a, :truncate), 'ab', '... :truncate empties it first';
is after(:mode<wo>, :append), '0123456789ab', ':mode<wo>, :append';
is after(:r, :w), 'ab23456789', ':r, :w is :rw';

my $missing = $dir.add('missing');
for (:mode<wo>,), (:mode<rw>,), (:append,), (:truncate,) -> @flags {
    my $h = $missing.open(|@flags.Capture);
    ok $h ~~ Failure, "{@flags.raku} does not create a file";
    $h.so;
}
nok $missing.e, '... indeed';

my $f = $dir.add('units');
$f.spurt(buf16.new(68, 775));
is $f.slurp(:bin).list, (68, 0, 7, 3), 'spurt writes all bytes of a buf16';
$f.spurt(buf32.new(1));
is $f.s, 4, '... of a buf32';
{
    my $h = $f.open(:w, :bin);
    $h.write(buf16.new(1, 2));
    $h.close;
    is $f.s, 4, '.write does too';
}

$f.spurt("a b\nc\nd");
{
    my $h = $f.open;
    is-deeply $h.lines(0).List, (), '.lines(0) reads nothing';
    is-deeply $h.lines(1).List, ('a b',), '... and leaves the first line';
    is-deeply $h.words(0).List, (), '.words(0)';
    $h.slurp(:close);
    nok $h.opened, '.slurp(:close) closes the handle';
}
$f.spurt("\xE9,b", :enc<latin1>);
is-deeply $f.open(:enc<latin1>).split(',').List, ('é', 'b'), '.split decodes with the encoding';
is-deeply $f.open(:enc<latin1>).comb(/\w/).List, ('é', 'b'), '.comb too';

# --- a handle that is not open yet
is IO::Handle.new.encoding, 'utf8', 'the encoding of an unopened handle';
nok IO::Handle.new(:bin).encoding.defined, '... of a binary one';
is-deeply IO::Handle.new.nl-in.List, ("\n", "\r\n"), 'its line separators';
{
    my $h = IO::Handle.new(:path($f), :nl-in['x']);
    is $h.nl-in.join, 'x', 'the ones it was given';
    $h.nl-in = ',';
    $h.encoding('latin1');
    $h.chomp = False;
    nok $h.chomp, '.chomp can be set';
    $h.chomp = True;
    is $h.nl-in, ',', 'they can be set';
    $h .= open;
    is $h.get, 'é', '... and .open uses them';
    $h.close;
}

throws-like { IO::CatHandle.new($missing) }, Exception, message => /'Failed to open file'/,
    'IO::CatHandle.new on a missing file dies';
