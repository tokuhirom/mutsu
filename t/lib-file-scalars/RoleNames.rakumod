unit module RoleNames;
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
class Plain is export does In {
    method class-state { @a.join(" ") ~ "|$n|" ~ %h<k> }
    method class-edit  { $n++; @a.push(7); %h<k>++; 1 }
    method class-set   { $n = 8; @a = 8, 9; %h = k => 8; 1 }
}
class Own is export does In {
    my @a = 50, 51;
    my $n = 50;
    my %h = k => 50;
    method class-state { @a.join(" ") ~ "|$n|" ~ %h<k> }
    method class-edit  { $n++; @a.push(7); %h<k>++; 1 }
}
sub file-state is export { @a.join(" ") ~ "|$n|" ~ %h<k> }
