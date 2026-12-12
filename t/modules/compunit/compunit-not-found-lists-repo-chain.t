use v6;
use Test;

plan 6;

# A module nothing on `$*REPO`'s chain holds is reported with the chain,
# head first, one repository per line, as rakudo does (#21210): a built-in
# link by its prefix, a user link by its `Str`.

my $dir = $*TMPDIR.add("mutsu-21210-{$*PID}");
$dir.mkdir;
END { try $dir.rmdir }

{
    use lib $*TMPDIR.add("mutsu-21210-{$*PID}").absolute;
    try require ::('Nope::Never21210');
    isa-ok $!, X::CompUnit::UnsatisfiedDependency, 'not found';
    my @lines = $!.message.lines;
    is @lines[0], 'Could not find Nope::Never21210 in:', 'the first line names the module';
    is @lines[1], '    ' ~ $dir.absolute, 'the chain starts at the use lib directory';
}

class Masker does CompUnit::Repository {
    method need($spec, |c) { $!next-repo.need($spec, |c) }
    method loaded() { () }
    method id() { 'masker' }
    method path-spec() { 'masker#' }
}

my $masker = Masker.new;
CompUnit::RepositoryRegistry.use-repository($masker);
try require ::('Nope::Never21210');
isa-ok $!, X::CompUnit::UnsatisfiedDependency, 'not found behind a user repository';
my @lines = $!.message.lines;
is @lines[1], '    ' ~ ~$masker, 'a user repository is listed by its Str';
ok @lines.elems > 2, 'the rest of the chain follows it';
