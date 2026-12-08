# A package-less module file whose sub reads the imported enum member
# (Terminal::Table's `create-generator`, #20523).
use PackagelessSubImports::Style;

sub table-style(:$style = Style::Default::ASCII) is export {
    "$style " ~ Style.default(:$style)
}
sub body-style() is export { Style::Default::SINGLE.Str }
