use super::*;
use crate::lvalue_call::writeback_arg_index;

#[test]
fn runtime_reader_names_optional_and_index_arguments() {
    let values: Vec<_> = ["target", "method", "method-args", "index", "value", "name"]
        .into_iter()
        .map(|s| Value::str(s.to_string()))
        .collect();
    let Some(ValueLvalueCall::AssignMethod(method)) = classify_values(ASSIGN_METHOD, &values)
    else {
        panic!("assign method");
    };
    assert_eq!(method.invocant.as_str(), Some("target"));
    assert_eq!(method.value.as_str(), Some("index"));
    assert_eq!(method.target_var.and_then(Value::as_str), Some("value"));
    assert_eq!(writeback_arg_index(ASSIGN_METHOD, values.len()), Some(4));

    let Some(ValueLvalueCall::IndexAssignMethod(with_args)) =
        classify_values(INDEX_ASSIGN_METHOD, &values)
    else {
        panic!("index assign with method args");
    };
    assert_eq!(
        with_args.method_args.and_then(Value::as_str),
        Some("method-args")
    );
    assert_eq!(with_args.index.as_str(), Some("index"));
    assert_eq!(with_args.value.as_str(), Some("value"));
    assert_eq!(with_args.target_var.as_str(), Some("name"));
    assert_eq!(
        writeback_arg_index(INDEX_ASSIGN_METHOD, values.len()),
        Some(5)
    );

    let no_args = [&values[0], &values[1], &values[3], &values[4], &values[5]];
    let no_args: Vec<_> = no_args.into_iter().cloned().collect();
    let Some(ValueLvalueCall::IndexAssignMethod(without_args)) =
        classify_values(INDEX_ASSIGN_METHOD, &no_args)
    else {
        panic!("index assign without method args");
    };
    assert!(without_args.method_args.is_none());
    assert_eq!(without_args.index.as_str(), Some("index"));
    assert_eq!(
        writeback_arg_index(INDEX_ASSIGN_METHOD, no_args.len()),
        Some(4)
    );
    assert!(classify_values(INDEX_ASSIGN_METHOD, &no_args[..4]).is_none());

    let Some(ValueLvalueCall::IndexDeleteMethod(delete)) =
        classify_values(INDEX_DELETE_METHOD, &no_args[..4])
    else {
        panic!("index delete");
    };
    assert_eq!(delete.index.as_str(), Some("index"));
    assert_eq!(delete.target_var.as_str(), Some("value"));
    assert_eq!(writeback_arg_index(INDEX_DELETE_METHOD, 4), Some(3));
}

#[test]
fn runtime_reader_names_routine_and_callable_arguments() {
    let args: Vec<_> = ["callee", "args", "value", "target"]
        .into_iter()
        .map(|s| Value::str(s.to_string()))
        .collect();
    let Some(ValueLvalueCall::AssignNamedSub(named)) = classify_values(ASSIGN_NAMED_SUB, &args)
    else {
        panic!("named sub assignment");
    };
    assert_eq!(named.routine.as_str(), Some("callee"));
    assert_eq!(named.call_args.as_str(), Some("args"));
    assert_eq!(named.last.as_str(), Some("value"));
    assert_eq!(named.target_var.and_then(Value::as_str), Some("target"));
    assert!(named.target_slot.is_none());
    let mut with_slot = args.clone();
    with_slot.push(Value::int(3));
    let Some(ValueLvalueCall::AssignNamedSub(named)) =
        classify_values(ASSIGN_NAMED_SUB, &with_slot)
    else {
        panic!("named sub assignment with a slot");
    };
    assert_eq!(named.target_slot.and_then(Value::as_int), Some(3));
    let Some(ValueLvalueCall::IncDecNamedSub(incdec)) =
        classify_values(INCDEC_NAMED_SUB, &args[..3])
    else {
        panic!("named sub increment");
    };
    assert_eq!(incdec.last.as_str(), Some("value"));
    let Some(ValueLvalueCall::AssignCallable(callable)) =
        classify_values(ASSIGN_CALLABLE, &args[..3])
    else {
        panic!("callable assignment");
    };
    assert_eq!(callable.callable.as_str(), Some("callee"));
    assert_eq!(callable.call_args.as_str(), Some("args"));
    assert_eq!(callable.value.as_str(), Some("value"));
    assert!(classify_values(ASSIGN_CALLABLE, &args[..2]).is_none());
}
