use Test;

plan 6;

# A role's body and the file of a class that composes it declare variables of
# the same names: the class's methods mean the file's.
my @a = 1, 2;
my $n = 1;
my %h = k => 1;
role In {
    my @a = 30, 31;
    my $n = 30;
    my %h = k => 30;
    method role-state { @a.join(" ") ~ "|$n|" ~ %h<k> }
    method role-edit  { $n++; @a.push(5); %h<k>++; 1 }
}
class Plain does In {
    method class-state { @a.join(" ") ~ "|$n|" ~ %h<k> }
    method class-edit  { $n++; @a.push(7); %h<k>++; 1 }
    method class-set   { $n = 8; @a = 8, 9; %h = k => 8; 1 }
}
class Own does In {
    my @a = 50, 51;
    my $n = 50;
    my %h = k => 50;
    method class-state { @a.join(" ") ~ "|$n|" ~ %h<k> }
    method class-edit  { $n++; @a.push(7); %h<k>++; 1 }
}
sub file-state { @a.join(" ") ~ "|$n|" ~ %h<k> }

sub check($when, $plain, $plain-role, $file, $own, $own-role) {
    subtest $when, {
        plan 5;
        is Plain.class-state, $plain, 'the class';
        is Plain.role-state, $plain-role, "its role's";
        is file-state(), $file, "the file's";
        is Own.class-state, $own, 'the class with variables of its own';
        is Own.role-state, $own-role, "its role's";
    }
}

my ($file, $role, $own) = '1 2|1|1', '30 31|30|30', '50 51|50|50';
check 'at the start', $file, $role, $file, $own, $role;
Plain.class-edit;
$file = '1 2 7|2|2';
check "after an edit in the class", $file, $role, $file, $own, $role;
Plain.role-edit;
my $edited = '30 31 5|31|31';
check "after an edit in the role", $file, $edited, $file, $own, $role;
Own.class-edit;
$own = '50 51 7|51|51';
check "after an edit in the other class", $file, $edited, $file, $own, $role;
Own.role-edit;
check "after an edit in its role", $file, $edited, $file, $own, $edited;
Plain.class-set;
$file = '8 9|8|8';
check "after an assignment in the class", $file, $edited, $file, $own, $edited;
