use Test;

# An object in `$*OUT` that has only a `.print` receives what `say` and `put`
# render.

plan 3;

class Sink { has @.got; method print(*@a) { @!got.push: @a.join; True } }
my $o = Sink.new;
{
    my $*OUT = $o;
    say "a", <b c>;
    put "a", <b c>;
}
like $o.got[0], /^ 'a(b c)'/, 'say renders by .gist';
like $o.got.join, /'ab c'/, 'put renders by .Str';

my $p = Sink.new;
$p.say("a", <b c>);
$p.put("a", <b c>);
is-deeply $p.got, ["a(b c)\n", "ab c\n"], '.say and .put of the object itself';
