# What a sub stores in a variable before its declaration runs is kept

`init(); my %table; sub init { %table<a> = 1 }` left `%table` empty: the
declaration started the variable over. A declaration without an initializer now
keeps what a sub of its scope stored (#23696).
