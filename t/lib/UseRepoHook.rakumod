sub EXPORT(--> Map) {
    # FindBin::libs' shape: a module's EXPORT adds a repository for good.
    CompUnit::RepositoryRegistry.use-repository:
        CompUnit::Repository::FileSystem.new:
            :prefix($?FILE.IO.parent.parent.add("lib-use-repository-hook").absolute);
    Map.new
}
unit module UseRepoHook;
