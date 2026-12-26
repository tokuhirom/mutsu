use Test;

# An empty string is no path, and `rmdir` answers what it removed (#24311).

plan 21;

my $error = 'Must specify a non-empty string as a path';
my %calls =
    IO      => { "".IO },
    new     => { IO::Path.new("") },
    slurp   => { slurp "" },
    spurt   => { spurt "", "a" },
    open    => { open "" },
    dir     => { dir "" },
    mkdir   => { mkdir "" },
    rmdir   => { rmdir "" },
    unlink  => { unlink "" },
    copy    => { copy "", "a" },
    copy-to => { copy "a", "" },
    rename  => { rename "", "a" },
    symlink => { symlink "", "a" },
    chmod   => { chmod 0o600, "" },
    indir   => { indir "", { 1 } };
for %calls.sort(*.key) {
    throws-like .value, Exception, message => $error, .key;
}

my $dir = $*TMPDIR.add("mutsu-rmdir-{$*PID}-{(^1000000).pick}");
mkdir $dir;
my ($a, $b, $full) = <a b full>.map({ ~$dir.add($_) });
mkdir $_ for $a, $b, "$full/inner";
is-deeply rmdir($a, $b, $full, "$dir/none"), [$a, $b], 'the paths that were removed';
nok $a.IO.e, 'are gone';
ok $full.IO.d, 'one that is not empty stays';
is-deeply rmdir("$dir/none"), [], 'none';
throws-like { rmdir() }, X::NoZeroArgMeaning, 'rmdir()';
throws-like { unlink() }, X::NoZeroArgMeaning, 'unlink()';
rmdir "$full/inner", $full, $dir;
