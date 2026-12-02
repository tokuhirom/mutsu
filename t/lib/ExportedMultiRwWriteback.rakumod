unit module ExportedMultiRwWriteback;

class Box is export {
    has $.v;
    method with-v($v) { self }
}

proto sub apply-box(|) is export {*}
multi sub apply-box(Box:D $sf is rw, Box:D $new) {
    ($sf = $new.with-v($sf.v))<>
}
multi sub apply-box(Str:D $string is rw, Box:D $sf) {
    ($string = $sf.with-v($string))<>
}
