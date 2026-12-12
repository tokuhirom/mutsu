# A role whose exported trait fills a role-body `my @seen` that the role's
# methods read (t/oo/role/role-body-static-aggregate-shared-with-sub.t).
role RoleBodyStaticTagged {
    my @seen;
    my %by-name;
    multi sub trait_mod:<is>(Attribute $a, :$tagged!) is export {
        @seen.push: $tagged;
        %by-name{$a.name} = $tagged;
    }
    method seen() { @seen.elems }
    method by-name() { %by-name.keys.sort.join(',') }
}
