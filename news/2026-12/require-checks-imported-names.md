# `require` refuses names the module does not export

`require M <&name>` imported any routine or variable of the module, and passed
over a name it did not have. It now imports what the module exports by default,
and dies with `X::Import::MissingSymbols` naming the rest:

```raku
require Test <&nosuch>;
# Trying to import from 'Test', but the following symbols are missing: &nosuch
```

Also fixed: `$?MODULE` inside a class or package is the enclosing module, an
operator imported from a module works under `Z`, `X` and `R`, and
`CompUnit::RepositoryRegistry.repository-for-spec` takes a plain directory.
