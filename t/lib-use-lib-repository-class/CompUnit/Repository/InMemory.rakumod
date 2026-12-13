# A repository that serves module sources from memory through
# CompUnit::Loader.load-source, as CompUnit::Repository::Tar serves them from
# an archive.
class CompUnit::Repository::InMemory does CompUnit::Repository {
    has $.prefix;
    has %!loaded;

    my %sources =
        'InMemoryGreeter' => 'unit module InMemoryGreeter; sub greet is export { "hello from memory" }',
    ;

    method short-id { 'inmemory' }
    method id { "inmemory#$!prefix" }
    method path-spec { "CompUnit::Repository::InMemory#$!prefix" }
    method loaded { %!loaded.values }

    method need(CompUnit::DependencySpecification $spec,
                CompUnit::PrecompilationRepository $precomp = self.precomp-repository) {
        with %sources{$spec.short-name} -> $source {
            return %!loaded{$spec.short-name} //= CompUnit.new(
                handle      => CompUnit::Loader.load-source($source.encode),
                short-name  => $spec.short-name,
                repo        => self,
                repo-id     => $spec.short-name,
                precompiled => False,
            );
        }
        self.next-repo.need($spec, $precomp)
    }

    method load(IO::Path $file) {
        return self.need(CompUnit::DependencySpecification.new(:short-name<InMemoryGreeter>))
            if $file.Str eq 'mem/InMemoryGreeter.rakumod';
        self.next-repo.load($file)
    }
}
