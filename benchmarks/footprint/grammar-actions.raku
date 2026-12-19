# Hot-code footprint workload (ADR-22730 D2): a grammar with an actions class
# building objects -- protoregexes, captures, `make`/`made` and quantified
# subrules. Deterministic; sized for about 0.3G instructions on a release
# build. Measured by scripts/footprint.py, not by the bench series.

grammar Conf {
    token TOP { <.ws> [<section> <.ws>]* }
    token section { '[' $<name>=[\w+] ']' \n [<entry> \n]* }
    proto token value {*}
    token value:sym<num>  { '-'? \d+ ['.' \d+]? }
    token value:sym<bool> { 'true' | 'false' }
    token value:sym<str>  { '"' $<text>=[<-["]>*] '"' }
    token value:sym<list> { '[' <value>* % [',' \h*] ']' }
    token entry { $<key>=[\w+] \h* '=' \h* <value> }
}

class Entry { has $.key; has $.value }
class Section { has $.name; has @.entries }

class ConfActions {
    method TOP($/) { make $<section>.map(*.made).List }
    method section($/) {
        make Section.new(name => ~$<name>, entries => $<entry>.map(*.made))
    }
    method entry($/) { make Entry.new(key => ~$<key>, value => $<value>.made) }
    method value:sym<num>($/)  { make +$/ }
    method value:sym<bool>($/) { make $/ eq 'true' }
    method value:sym<str>($/)  { make ~$<text> }
    method value:sym<list>($/) { make $<value>.map(*.made).List }
}

my $text = (^40).map(-> $s {
    "[section$s]\n" ~ (^8).map(-> $e {
        "key$e = " ~ ($e %% 4 ?? "\"text $s $e\"" !! $e %% 3 ?? 'true'
                     !! $e %% 2 ?? "[1, 2, $e]" !! "$s.$e")
    }).join("\n") ~ "\n"
}).join("\n");

my $total = 0;
for ^6 {
    my $conf = Conf.parse($text, :actions(ConfActions)).made;
    for @$conf -> $section {
        $total += $section.entries.elems;
        $total += $_.value ~~ Positional ?? $_.value.elems !! 1 for $section.entries;
    }
}
say $total;
