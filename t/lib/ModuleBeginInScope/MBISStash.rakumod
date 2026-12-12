unit module MBISStash;
my sub hello { "stash" }
sub mbis-stash is export { BEGIN OUR::<&hello> := &hello; OUR::<&hello>() }
