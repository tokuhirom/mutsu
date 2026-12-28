use Test;
plan 8;

# Naming a package with :: does not open its parent body (#24689).
module Qi::Log { our $v = 9; our @items = 1, 2 }
module Qi::User {
    our $local = 4;
    nok $Log::v.defined, 'a sibling scalar is not in scope';
    nok @Log::items.defined, 'a sibling array is not in scope';
    nok $Qi::local.defined, 'a prefix cannot borrow the bare local';
    nok $User::local.defined, 'the last segment is not a local alias';
    is $Qi::User::local, 4, 'the full name still resolves';
    our sub read { $Log::v }
}
nok Qi::User::read().defined, 'a named routine also skips the sibling';

module Outer {
    module Log { our $v = 7 }
    module User { is $Log::v, 7, 'an enclosing body makes Log visible' }
}
module Owner::Child { our $v = 5 }
module Owner { is $Child::v, 5, 'the current package can see its child' }
