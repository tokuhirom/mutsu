# A module that is not found is reported with `$*REPO`'s chain

`X::CompUnit::UnsatisfiedDependency` now lists the repositories that were searched, head
first, one per line, as rakudo's message does, instead of the placeholder
`(module repositories)` (#21210):

```
$ mutsu -I lib -e 'require Nope'
Could not find Nope in:
    /home/user/proj/lib
    /root/.local/share/mutsu/repo/site
    /root/.local/share/mutsu/repo/core
```

A built-in repository is listed by its prefix and a user `CompUnit::Repository` by its `Str`
(`Masker<42>`). The listing comes from the chain the search walked
(`Interpreter::module_not_found`), so the error names the same repositories `$*REPO.repo-chain`
does. The bundled batteries, an implicit tail rather than a visible link, are not listed.
