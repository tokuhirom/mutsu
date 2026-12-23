unit class ClassBodyTraitHandler;

# The handler calls a routine declared below it, and a `&name` value of one
# declared above it (#23120, the shape of Getopt::Long).
sub name-of($param) { $param.name }
multi sub trait_mod:<is>(Sub $sub, :$listed!) is export {
    our @seen.push: names($sub).join(',');
}
sub names(&code) { &code.signature.params.map(&name-of) }
our sub seen() { our @seen }
