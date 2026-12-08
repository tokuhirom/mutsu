use ClassOwnName::Style;
use ClassOwnName::Gen;
sub make(:$style = Style::Default::ASCII) is export {
    Gen.new(style => Style.default(:$style)).s.x
}
sub own-name() is export { Style.own-name }
sub line-width() is export { style-line-width() }
