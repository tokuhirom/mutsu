# Named regex backreferences accept both sigils

In a regex, `@<x>` without an equals sign matches the same captured text
as `$<x>`. It used to cause an internal RakuAST error (#25211). If the
name captured several adjacent pieces, the backreference now matches
the whole final run of adjacent captures.
