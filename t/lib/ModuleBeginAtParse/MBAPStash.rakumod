unit module MBAPStash;
my sub hello { 'stash' }
BEGIN OUR::<&hello> := &hello;
