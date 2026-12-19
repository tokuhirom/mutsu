use Test;

plan 6;

# A named alias whose outer key spells a positional parameter's name
# (`$d`, `:d(:$dir)`) binds the alias, not the positional (#22825).
class C {
    method m(Str $d = "", :d(:$dir) = 3) { ($d, $dir) }
    method opt($d?, :d(:$dir)) { ($d, $dir) }
    method req($d, :d(:$dir)) { ($d, $dir) }
    method new(Str $d = '', :d(:$dir) = $d || '.', *%_ ()) { $dir }
}
is-deeply C.m(dir => "x"), ("", "x"), 'alias by its inner name, positional omitted';
is-deeply C.m(d => "x"), ("", "x"), 'alias by its outer name';
is-deeply C.opt(dir => "x"), (Any, "x"), 'optional positional with no default';
is-deeply C.req(1, dir => "x"), (1, "x"), 'required positional passed';
is C.new(dir => "x"), "x", 'alias default that reads the positional, alias passed';
is C.new("y"), "y", 'alias default that reads the positional, positional passed';
