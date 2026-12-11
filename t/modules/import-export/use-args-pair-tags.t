use Test;
use lib 't/lib';

# A colon pair in a `use` argument list is an import tag wherever it stands:
# only the positionals reach `sub EXPORT` (Typesafe::XHTML::Writer's
# `use Typesafe::XHTML::Writer ExtendedHTML, :span`).

plan 9;

{
    use UseArgsPairTags 'A', :tagged;
    is export-args(), '["A"] {}', 'a pair after a positional is not an EXPORT argument';
    is tagged(), 'tagged', '... it selects its tag';
}

{
    use UseArgsPairTags :tagged, 'B', 'C';
    is export-args(), '["B", "C"] {}', 'positionals after a leading pair';
}

{
    use UseArgsPairTags 'D', tagged => 1;
    is tagged(), 'tagged', 'a fat-arrow pair is a tag too';
}

{
    use UseArgsPairTags (:tagged);
    is tagged(), 'tagged', 'a single tag can be parenthesized';
    is export-args(), '[] {}', 'a parenthesized tag does not become an EXPORT argument';
}

{
    use UseArgsPairTags (:tagged :DEFAULT);
    is tagged() ~ ordinary(), 'taggedordinary', 'a parenthesized list can select multiple tags';
}

{
    use UseArgsPairTags ('E', :tagged);
    is export-args(), '["E"] {}', 'only the positional in a parenthesized mixed list reaches EXPORT';
    is tagged(), 'tagged', 'the pair in that list selects the ordinary export';
}
