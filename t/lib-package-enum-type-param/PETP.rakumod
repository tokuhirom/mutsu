unit module PETP;

enum Field (:Severity(86), :Message(77));

multi map-type(Int) { 'int' }
multi map-type(Field) { 'field' }

my role Mapping[Any:U $k, Any:U $v] {
    my $key-kind = map-type($k);
    method key-kind { $key-kind }
}
multi map-type(Hash:U $h) { Mapping[$h.keyof, $h.of] }

our sub key-kind() { map-type(Hash[Int, Field]).key-kind }
our sub keyof-is-field() { Hash[Int, Field].keyof === Field }
