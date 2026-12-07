# `nqp::nativecallinvoke` uses the NativeCall FFI path

`nqp::nativecallinvoke` now calls a built NativeCall callsite with an array of
decontainerized arguments. It shares the same marshalling, native call, and
return boxing as `nqp::nativecall`; both names compile to `OpCode::NqpOp`.
