use RequireSigOwnScope::Style;
use RequireSigOwnScope::Gen;
sub make() is export { my Gen $g .= new(style => Style.default); $g.s.^name }
