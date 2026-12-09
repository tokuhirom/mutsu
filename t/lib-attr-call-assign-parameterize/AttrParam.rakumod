unit class AttrParam;
class Storage {
    my role Typed[::T] { method request($k) { "request $k " ~ T.^name } }
    method ^parameterize(Mu:U \this, Mu \T) {
        my $type := this.^mixin: Typed[T];
        $type.^set_name: this.^name ~ '[' ~ T.^name ~ ']';
        $type
    }
}
has Storage[Int] $.neg .= new;
