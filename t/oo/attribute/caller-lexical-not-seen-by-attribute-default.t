use Test;
use lib $?FILE.IO.parent(3).add('lib').Str;
use AttrDefaultTopicFilter;

# #19956: a caller's lexical named like the attribute (`$topic`) must not leak
# into the module class's attribute default `to-matcher($!topic)`. In
# Protocol::MQTT's t/01-filter, the matcher for '$SYS/#' came out as the
# caller's '/' string, so every "should not match" check failed. Checked
# against rakudo.

plan 4;

sub far(Str $topic) { Filt.new(:$topic) }

for ('/' => <# /#>,) -> (:key($topic), :value(@should-match)) {
    subtest "Topic $topic", {
        plan 4;
        for @should-match -> $filter {
            cmp-ok $topic, '~~', far($filter), "'$topic' matches '$filter'";
        }
        my $f = far('$SYS/#');
        is $f.matcher-kind, 'Regex', q[the '$SYS/#' matcher is built from its own topic];
        cmp-ok $topic, '!~~', $f, q['/' does not match '$SYS/#'];
    }
}

my $topic = '/';
is far('$SYS/+').matcher-kind, 'Regex', 'a file-scope $topic does not leak either';
nok '/' ~~ far('$SYS/+'), q['/' does not match '$SYS/+'];
ok '$SYS/x' ~~ far('$SYS/+'), q['$SYS/x' matches '$SYS/+'];
