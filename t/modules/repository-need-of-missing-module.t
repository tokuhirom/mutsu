use Test;

# `need` of a module that no repository of the chain holds is an error that
# names it.

plan 5;

my $dir = $*TMPDIR.add("no-modules-$*PID");
$dir.mkdir;
sub remove(IO::Path $dir) {
    .d ?? remove($_) !! .unlink for $dir.dir;
    $dir.rmdir;
}
END remove($dir);
my $spec = CompUnit::DependencySpecification.new(:short-name<Not::A::Module>);
my $missing = 'X::CompUnit::UnsatisfiedDependency';

my $files = CompUnit::Repository::FileSystem.new(prefix => $dir.absolute);
throws-like { $files.need($spec) }, ::($missing), 'a FileSystem repository',
    message => /'Could not find Not::A::Module in:'/;
throws-like { CompUnit::Repository::Installation.new(prefix => $dir.absolute).need($spec) },
    ::($missing), 'an Installation repository',
    message => /'Could not find Not::A::Module in:'/;
throws-like { $*REPO.need($spec) }, ::($missing), 'the head of the chain';

my class Last does CompUnit::Repository {
    has $.asked = 0;
    method need($spec, |) {
        $!asked++;
        CompUnit.new(:short-name<FromLast>, :repo(self), :repo-id<last>, handle => CompUnit::Handle.new)
    }
    method loaded() { () }
    method id() { 'last' }
}
my $last = Last.new;
my $chained = CompUnit::Repository::FileSystem.new(prefix => $dir.absolute);
$chained.next-repo = $last;
is $chained.need($spec).short-name, 'FromLast', 'the next repository answers';
is $last.asked, 1, 'asked once';
