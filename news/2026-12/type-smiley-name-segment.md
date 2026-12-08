# A type name ending in `::U` is not a smiley

About thirty places across the parser, compiler, VM, runtime and RakuAST layer
stripped a definedness smiley with their own `strip_suffix(":D")` chain, and
each read the last segment of a package-qualified name as one:
`Pod::FormattingCode::U` became `Pod::FormattingCode:`. Pod::To::Anything (and
App::Rakuman and Pod::To::HTML::Section through it) declares exactly such
subsets and names them in role methods, so it failed to load with "Invalid
typename 'Pod::FormattingCode::U:D' in parameter declaration"; `my Pod::D $x`
failed to parse. The chains now share one helper, `crate::type_smiley`, which
splits a smiley off only when the colon before it is not part of a `::`.
Found by the REA-only ecosystem sweep (ADR-20342).
