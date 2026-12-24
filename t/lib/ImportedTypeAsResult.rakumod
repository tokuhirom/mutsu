use ImportedTypeAsResult::Rendered;

class ImportedTypeAsResult is export {
    method make(--> Rendered) { Rendered.new(a => 1) }
    method take(Rendered $r)  { $r.a }
}
