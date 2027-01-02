module BodyImportTypeUser {
    use BodyImportTypes;
    sub mk($v --> BX) is export { BX.new(:$v) }
    sub bad($v --> BX) is export { $v }
    sub par(--> Str) is export { NT[Str].^name ~ NT[Int].new.t }
    sub plain is export { NT[Str].new.t }
    sub shadow is export { my constant BX = Str; sub g($x --> BX) { $x }; (g("a"), (try { g(3) } // 'died')) }
    class C { method m($v --> BX) { BX.new(:$v) }; method b(--> BX) { 5 } }
    role R { method m($v --> BX) { $v }; method t { NT[Int].new.t } }
    class E does R { }
}
