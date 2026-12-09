use Test;

# A declarator block's `gist` is `Pod::Block::Declarator`'s row: the `#|`
# leading and `#=` trailing comments, newline-joined, as its `Str`; `.raku`
# keeps the instance form (ADR-11276 §9.235).

plan 6;

#| leading doc
sub foo { }
#= trailing doc

is &foo.WHY.gist, "leading doc\ntrailing doc", 'gist is the documentation text';
is &foo.WHY.gist, &foo.WHY.Str, 'gist is its Str';
ok &foo.WHY.raku.starts-with('Pod::Block::Declarator.new'), 'raku keeps the instance form';
my $m = 'gist';
is &foo.WHY."$m"(), "leading doc\ntrailing doc", 'a dynamic name reaches the same row';
ok &foo.WHY.can('gist').elems >= 1, '.can sees the gist';

#| class doc
class K { }
is K.WHY.gist, 'class doc', 'a class declarator gists as its text';
