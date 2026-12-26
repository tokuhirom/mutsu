use Test;

# A sigilless variable is the one of the scope the code is written in, also when
# the block that calls the code declares another of the same name (#24597).

plan 7;

my \s = 1;

sub method { my class K { method z { s } }; K }
sub attribute { my class K { has $.x = s; has $.y = s + 1 }; K }
sub role-attribute { my role K { has $.x = s }; K }
sub rule { my regex r { <{s}> }; "12" ~~ /<r>/; ~$/ }
sub literal { "12" ~~ /<{s}>/; ~$/ }

{
    my \s = 2;
    is method().z, 1, 'in a method';
    is attribute().new.x, 1, "in an attribute's default";
    is attribute().new.y, 2, 'in an expression there';
    is role-attribute().new.x, 1, "in the default of a role's attribute";
    is rule(), '1', 'in the code of a regex declaration';
    is literal(), '1', 'in the code of a regex literal';
    is s, 2, 'the block has its own';
}
