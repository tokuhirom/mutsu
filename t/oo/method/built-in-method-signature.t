use Test;

# The method object of a built-in method has Rakudo's package and signature.

plan 27;

# --- a multi: its dispatcher's
is Str.^find_method("chars").signature.gist, '(Cool $:: *%)', 'the signature of Str.chars';
is Str.^find_method("chars").package.^name, 'Cool', 'Cool declares it';
is Str.^lookup("uc").arity, 1, 'arity';
is Str.^lookup("uc").count, 1, 'count';
is Str.^lookup("uc").raku, 'proto method uc (Cool $:: *%) {*}', '.raku is the proto';
ok Str.^lookup("uc").signature === Str.^lookup("uc").signature, 'one signature object';

# --- an only method
my $abs = Int.^lookup("abs");
is $abs.signature.gist, '(Int:D $:: *%_ --> Int:D)', 'the signature of Int.abs';
is $abs.package.^name, 'Int', 'its package';
is $abs.count, 1, 'its count';
is $abs.returns.^name, 'Int:D', 'its return type';
like $abs.raku, /^ 'method abs (Int:D $:: *%_ --> Int:D) { #`(' .* ') ... }' $/, '.raku is no proto';
is $abs.(-3), 3, 'it can be called';

# --- parameters
is List.^lookup("push").signature.params.elems, 2, 'an invocant and a capture';
ok List.^lookup("push").signature.params[0].invocant, 'the first is the invocant';
is Promise.^lookup("then").signature.gist, '(Promise:D $:: &code, :$synchronous, *%_)', 'named parameters';
is IO::Path.^lookup("slurp").signature.gist, '(IO::Path $:: *%_)', 'a nested type';
is Str.^methods.first(*.name eq "chars").package.^name, 'Cool', 'through .^methods';

# --- a subclass
class S is Str { }
is S.^lookup("uc").signature.gist, '(Cool $:: *%)', 'inherited by a class';

# --- .can answers the same objects
is "a".can("uc")[0].signature.gist, '(Cool $:: *%)', '.can';
is 5.can("abs").map(*.package.^name).join(" "), 'Int Cool', 'one for each class that declares it';
ok "a".can("uc")[0] === Str.^lookup("uc"), 'the object .^lookup answers';
is "ab".can("uc")[0]("cd"), 'CD', 'it can be called';
is "ab".can("substr")[0]("hello", 1, 2), 'el', '... with arguments';

# --- a role's own method takes the class the role is composed into
role R { method m(Int $x) { $x + 1 } }
is R.^lookup("m").signature.gist, '($?CLASS $:: Int $x, *%_)', 'the invocant of a method of a role';
is R.^lookup("m").(5, 1), 2, 'which takes any invocant';
class D does R { }
is D.^lookup("m").signature.gist, '(D $:: Int $x, *%_)', 'composed, it is the class';
is R.^lookup("m").package.^name, 'R', 'the package is the role';
