unit module AliasHeadUser;

use AliasHead::Nested;

our sub save($x) { to-json($x) }
our sub double($x) { twice($x) }
