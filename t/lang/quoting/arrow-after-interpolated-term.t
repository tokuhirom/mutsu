use v6;
use Test;

# `->` right after an interpolated variable is Perl 5's dereference, which
# Rakudo refuses at compile time.

my @arrow =
    q["$s->x"], q["$s->"], q["$s-> [0]"], q["$s->>x"], q["a$s->b"],
    q["@a[0]->x"], q["@a[]->x"], q["@a->x"], q["%h<a>->x"], q["%h{'a'}->x"], q["%h->x"],
    q["$s.uc()->x"], q["$($s)->x"], q["@($s)->x"], q["@$s->x"], q["$*CWD->x"], q["$/->x"], q["$0->x"], q["$<n>->x"],
    q["&f()->x"], q["&f->x"], q["%s->%s"],
    q[qq{$s->x}], q[Q:s"$s->x"], q[Q:f"&f()->x"], q[$t ~~ s/a/$s->b/], q[<<$s->x b>>], q["a" ~~ /"$s->x"/], q[grammar G { token TOP { "$s->x" } }];
my %deref =
    '"$s->[0]"' => '->[] as postfix dereferencer',
    '"$s->{a}"' => '->{} as postfix dereferencer',
    '"$s->(1)"' => '->() as postfix dereferencer';
my @text =
    q["$s\->x"] => 'x->x', q["$s ->x"] => 'x ->x', q["{$s}->x"] => 'x->x', q["$s.uc->x"] => 'x.uc->x',
    q["$s-1"] => 'x-1', q["$s=>x"] => 'x=>x', q['$s->x'] => '$s->x', q[Q:s"@a->$s"] => '@a->x', q["100%->$s"] => '100%->x';

plan @arrow + %deref + @text + 2;

my $prelude = 'my $s = "x"; my @a = 1; my %h = a => 1; my $t = "ab"; sub f { 1 }; ';

for @arrow -> $code {
    throws-like $prelude ~ $code, X::Obsolete, old => '-> as postfix', $code;
}
for %deref.sort -> (:key($code), :value($old)) {
    throws-like $prelude ~ $code, X::Obsolete, :$old, $code;
}
for @text -> (:key($code), :value($text)) {
    is EVAL($prelude ~ $code), $text, $code;
}

throws-like "my \$s = 1; qq:to/E/;\n\$s->x\nE\n", X::Obsolete, old => '-> as postfix', 'a heredoc';
is EVAL("my \$s = 1; qq:to/E/;\n\$s ->x\nE\n"), "1 ->x\n", 'a heredoc with a blank before the arrow';
