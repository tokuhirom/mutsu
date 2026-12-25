use Test;

plan 4;

my $hash = { :err(''), :out('0,1,2'), :status => 0 };

isa-ok $hash, Hash, "hash literal with colonpairs and fat-arrow entry produces a Hash";
is $hash<err>, "", "colonpair with explicit value is preserved";
is $hash<out>, "0,1,2", "multiple colonpair entries are preserved";
is $hash{"status\tTrue"}, 0, "a colonpair followed by => is the key, stringified as a pair (as in raku)";
