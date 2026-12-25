class TagSubs { }
my package EXPORT::extended { our sub which { "ext" }; our $v = "ext"; our sub only-ext { 7 } }
my package EXPORT::DEFAULT  { our sub which { "std" }; our $v = "std"; }
