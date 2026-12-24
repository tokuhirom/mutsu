class RequireScopeKinds {
    method load { require RequireScopeInner; ::("RequireScopeInner").^name }
    method missing { ::("RequireScopeInner") ~~ Failure }
}
sub scope-load is export { require RequireScopeInner; ::("RequireScopeInner").^name }
sub scope-missing is export { ::("RequireScopeInner") ~~ Failure }
