use v6;
use Test;

plan 4;

# A `use` of a unit a user repository built over a stash
# (`CompUnit::Handle.from-unit`) imports from the unit's export package:
# `DEFAULT` with no tags, a named tag's symbols with one, and `MANDATORY`
# always (#21291).

BEGIN {
    my package Def { our sub hi { 'exported-hi' } }
    my package Extra { our sub more { 'exported-more' } }
    my package Mandatory { our sub always { 'exported-always' } }
    my package Exp { }
    Exp.WHO<DEFAULT> := Def;
    Exp.WHO<extra> := Extra;
    Exp.WHO<MANDATORY> := Mandatory;
    my $unit := Stash.new;
    $unit<EXPORT> := Exp;
    my $handle = CompUnit::Handle.from-unit($unit);
    my $repo = class :: does CompUnit::Repository {
        method need($spec, |c) {
            return self.next-repo.need($spec, |c)
                unless $spec.short-name eq 'UseImp21291';
            CompUnit.new(:short-name<UseImp21291>, :handle($handle), :repo(self),
                :repo-id<mem-use-imp>)
        }
        method loaded() { () }
        method id() { 'mem' }
        method path-spec() { 'mem#' }
    }.new;
    CompUnit::RepositoryRegistry.use-repository($repo);
}

{
    use UseImp21291;
    is hi(), 'exported-hi', 'a plain use imports the DEFAULT exports';
    is always(), 'exported-always', 'and the MANDATORY ones';
}

{
    use UseImp21291 :extra;
    is more(), 'exported-more', 'a tag imports that tag\'s exports';
    is always(), 'exported-always', 'MANDATORY comes with a tag too';
}
