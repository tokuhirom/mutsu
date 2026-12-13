use Test;

plan 5;

# An `is required` attribute that a `submethod BUILD` binds counts as
# initialized, even when the bind got nothing (`:$!api` with no `:api`
# argument): rakudo's `nqp::attrinited` is true after the bind. An attribute
# BUILD leaves alone is still required (API::Discord's `Message`).

class N {
    has $.x is required;
    submethod BUILD(:$!x) { }
}
lives-ok { N.new }, 'a BUILD-bound required attribute needs no argument';
is N.new(x => 3).x, 3, '... and still binds one that is passed';

role R { has $.api is required }
class M does R {
    has $.cid is required;
    submethod BUILD(:$!cid, :$!api) { }
}
is M.new(cid => 1).cid, 1, 'a role attribute bound by the class BUILD';

class L does R {
    submethod BUILD() { }
}
throws-like { L.new }, X::Attribute::Required,
    'a required attribute BUILD does not touch still fails';

class P {
    has $.y is required;
}
throws-like { P.new }, X::Attribute::Required,
    'without a BUILD the default constructor still requires it';
