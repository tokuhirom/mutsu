unit module UseInBlockComputedStashVars;

# Variables exported under names the module computes: no `is export` trait
# names them, so only the loaded unit knows them.
for <uibcsAlpha uibcsBeta> -> $n {
    EXPORT::DEFAULT::{'$' ~ $n} := my $ = $n.uc;
}
our $uibcsPlain is export = 'plain';
