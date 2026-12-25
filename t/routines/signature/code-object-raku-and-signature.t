use Test;

# The `.raku` and `.signature` of methods, regexes and placeholder routines
# (#23785). Object ids are removed before comparing.

plan 47;

sub text($code) { $code.raku.subst(/ '|' \d+ /, '') }

class C {
    has $.a;
    method m($x) { }
    method typed(Int $x --> Str) { "" }
    method named(*@p, :$b = 3) { }
    method taking(|c) { }
    method self-text { text(&?ROUTINE) }
    submethod s { text(&?ROUTINE) }
    method again($n) { $n ?? &?ROUTINE(self, $n - 1) !! 'done' }
    multi method mm(Int $x) { }
    multi method mm(Str $x) { }
    proto method pm($, *%) {*}
    multi method pm(Int $x) { }
    method !p($x) { }
    method private-text { text(self.^find_private_method('p')) }
}

is text(C.^lookup('m')), 'method m (C $:: $x, *%_) { #`(Method) ... }', 'a method';
is text(C.^find_method('m')), text(C.^lookup('m')), '.^find_method';
is text(C.can('m')[0]), text(C.^lookup('m')), '.can';
is text(C.^lookup('typed')), 'method typed (C $:: Int $x, *%_ --> Str) { #`(Method+{Callable[Str]}) ... }',
    'a return type';
is text(C.^lookup('named')), 'method named (C $:: *@p, :$b = 3, *%_) { #`(Method) ... }', 'slurpy and named';
is text(C.^lookup('taking')), 'method taking (C $:: |c) { #`(Method) ... }', 'a capture takes the nameds';
is text(C.^lookup('s')), 'submethod s (C $:: *%_) { #`(Submethod) ... }', 'a submethod';
is text(C.^lookup('a')), 'method a (C:D $:: *%_) { #`(Method) ... }', 'an accessor';
is C.new.private-text, 'method p (C $:: $x, *%_) { #`(Method) ... }', 'a private method';
is C.self-text, 'method self-text (C $:: *%_) { #`(Method) ... }', '&?ROUTINE in a method';
is C.new.s, 'submethod s (C $:: *%_) { #`(Submethod) ... }', '&?ROUTINE in a submethod';
is C.again(3), 'done', '&?ROUTINE can be called with the invocant';

is C.^lookup('mm').raku, 'proto method mm (::T  $:: |) {*}', 'a multi without a proto';
is C.^lookup('mm').signature.gist, '(::T  $:: |)', 'its signature';
is C.^lookup('mm').arity, 1, 'its arity';
is C.^lookup('mm').count, Inf, 'its count';
is C.^lookup('pm').raku, 'proto method pm (C $:: $, *%) {*}', 'a declared proto';
is text(C.^lookup('mm').candidates[1]), 'multi method mm (C $:: Str $x, *%_) { #`(Method) ... }', 'a candidate';
ok Str.^lookup('uc').raku.starts-with('proto method uc ('), 'a built-in method';
is text([C.^lookup('m')]), '$[method m (C $:: $x, *%_) { #`(Method) ... }]', 'inside an array';

is text(method ($x) { }), 'method (Mu $:: $x, *%_) { #`(Method) ... }', 'an anonymous method';
is text(submethod ($x) { }), 'submethod (Mu $:: $x, *%_) { #`(Submethod) ... }', 'an anonymous submethod';
is (method ($x) { }).gist, '', 'its gist';
is (method (|c) { }).signature.gist, '(Mu $:: |c)', 'an anonymous method with a capture';
ok (method ($x) { }).signature.params[0].type =:= Mu, 'its invocant is a Mu';

my method lex(Int $x) { %_<z> // $x }
is text(&lex), 'method lex (Mu $:: Int $x, *%_) { #`(Method) ... }', 'a lexical method';
is &lex.signature.params.elems, 3, 'its parameters';
is 5.&lex(4), 4, 'a call without nameds';
is 5.&lex(4, :z(7)), 7, 'a lexical method takes any named argument';

grammar G { token t { a }; rule r { a b } }
is G.^lookup('t').raku.trim, 'token t { a }', "a grammar's token";
is G.^lookup('r').raku.trim, 'rule r { a b }', "a grammar's rule";
my regex rx { ab }
my token tk(Int $x) { ab }
is &rx.raku.trim, 'regex rx { ab }', 'a lexical regex';
is &rx.gist.trim, 'regex rx { ab }', 'its gist';
is &rx.signature.gist, '(Mu $:: *%_)', 'its signature';
is &tk.signature.gist, '(Mu $:: Int $x, *%_)', 'the signature of a token with a parameter';
is &tk.count, 2, 'its count';

sub pa { $^b; $^a }
sub ps { $^a; @_ }
sub ph { $:x; %_ }
is &pa.signature.gist, '(Mu $a, Mu $b)', 'placeholders are Mu';
is &ps.signature.gist, '(Mu $a, *@_)', 'a placeholder and @_';
is &ph.signature.gist, '(Mu :$x!, *%_)', 'a named placeholder and %_';
is &ps.count, Inf, 'the count with @_';
is ps(1, 2, 3).raku, '[2, 3]', '@_ is an Array of the rest';
is ph(:x, :y).raku, '{:y}', '%_ holds the rest';
ok \(1, 2) ~~ &ps.signature, 'the signature accepts the rest';
is &pa.assuming(1).signature.gist, '(Mu $b)', '.assuming takes a placeholder away';

my &block = { $^a; @_ };
is &block.signature.gist, '($a, *@_)', "a block's placeholder has no type";
is block(1, 2, 3).raku, '[2, 3]', 'a block with a placeholder and @_';
is &block.count, Inf, 'its count';
