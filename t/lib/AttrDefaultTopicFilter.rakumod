# Fixture for t/oo/attribute/caller-lexical-not-seen-by-attribute-default.t
# (#19956): a trimmed copy of Protocol::MQTT::Filter, whose matcher is built
# in an attribute default from `$!topic`.

our class Filt {
    my sub to-matcher(Str $filter) {
        return !*.starts-with('$') if $filter eq '#';
        my $anchor = True;
        my @matchers;
        for $filter.comb(/ '/#' | '/' | <-[/]>+ /) {
            when '/#' {
                @matchers.push: / '/' | $ /;
                $anchor = False;
                last;
            }
            when '+'  { @matchers.push: /<-[/]>*/ }
            default   { @matchers.push: $_ }
        }
        return @matchers.join if all(@matchers) ~~ Str;
        @matchers.push: / $ / if $anchor;
        @matchers.unshift: /^/;
        return @matchers.reduce({ /$^a$^b/ });
    }
    has Str:D $.topic is required;
    has Any:D $!matcher handles<ACCEPTS> = to-matcher($!topic);
    method matcher-kind() { $!matcher.^name }
}
