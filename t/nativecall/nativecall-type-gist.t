use Test;
use NativeCall;

plan 8;

my $type := CArray[uint8].new(5).WHAT;
is $type.gist, '(CArray[uint8])', 'CArray WHAT gists with its short name';
is $type.^name, 'NativeCall::Types::CArray[uint8]', 'the type retains its qualified name';
is $type.raku, 'NativeCall::Types::CArray[uint8]', 'raku prints the full type name';
is CArray[Pointer[uint8]].gist, '(CArray[Pointer[uint8]])',
    'the short name drops qualifiers from nested type arguments';
is Pointer[uint8].gist, '(NativeCall::Types::Pointer[uint8])',
    'Pointer retains its own gist method';
is CArray[uint8].gist, '(CArray[uint8])', 'the type object gists like instance WHAT';

module GistExample {
    our class Default { }
    our class Custom {
        method gist(Custom:U:) { 'custom ' ~ self.^name }
    }
}
role GistRole { }

is GistExample::Default.^mixin(GistRole).gist, '(Default+{GistRole})',
    'an ordinary mixin type uses the default short name';
is GistExample::Custom.^mixin(GistRole).gist, 'custom GistExample::Custom+{GistRole}',
    'a custom gist receives the composed type object';
