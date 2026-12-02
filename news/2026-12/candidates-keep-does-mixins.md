# A role mixed into a candidate stays on it

A routine's `.candidates` are its dispatcher's own objects in rakudo, so a
role a `does` mixes into one is still there the next time `.candidates` is
asked. EEL's `pattern` slang relies on that: it mixes its `CompiledPattern`
into routine objects and finds them again through `.candidates`. mutsu handed
out fresh objects each time (#19955):

```raku
role CP { has $.definition is rw }
class Fam { proto method item(|) {*}; multi method item(Int $x) { 1 }; multi method item(Str $x) { 2 } }
my $m = Fam.^find_method('item');
$_ does CP for $m.candidates;
.definition = 'x' for $m.candidates;   # mutsu: No such method 'definition'
```

Now:

- **Sub candidates.** A sub candidate shares its declaration's composition cell.
- **Method candidates.** A method object's `.candidates`, including the ones
  stored on a Method object already held, are viewed through each
  declaration's current composition.

A routine's `.candidates` and `.dispatchees` answer each candidate as its
routine currently is.
