//! The embedding API (ADR-22524 D9), used the way a host uses it: only
//! through `mutsu::embed`.

use mutsu::embed::{ErrorKind, Raku, RakuValue, check};

#[test]
fn run_collects_output_and_keeps_state() {
    let mut raku = Raku::builder().build();
    let out = raku
        .run("sub double($x) { $x * 2 }; say double(21)")
        .unwrap();
    assert_eq!(out.stdout, "42\n");
    assert_eq!(out.exit_code, 0);
    assert!(!out.exited);
    // The second run sees the first one's declarations, and only its own output.
    let out = raku.run("say double(4)").unwrap();
    assert_eq!(out.stdout, "8\n");
}

#[test]
fn stderr_is_collected_apart_from_stdout() {
    let mut raku = Raku::builder().build();
    let out = raku.run("say 1; note 'warn'").unwrap();
    assert_eq!(out.stdout, "1\n");
    assert_eq!(out.stderr, "warn\n");
}

#[test]
fn call_converts_values_both_ways() {
    let mut raku = Raku::builder().build();
    raku.run(
        "sub id($x) { $x }; sub pair-up(*@a) { %(a => @a.elems, b => @a.sum) }; \
         sub third() { 1/3 }; sub big() { 2 ** 70 }",
    )
    .unwrap();
    assert_eq!(
        raku.call("id", &[RakuValue::Int(5)]).unwrap(),
        RakuValue::Int(5)
    );
    assert_eq!(
        raku.call("id", &[RakuValue::Str("hi".into())]).unwrap(),
        RakuValue::Str("hi".into())
    );
    assert_eq!(
        raku.call("id", &[RakuValue::Bool(true)]).unwrap(),
        RakuValue::Bool(true)
    );
    assert_eq!(
        raku.call("third", &[]).unwrap(),
        RakuValue::Rat {
            numerator: 1,
            denominator: 3
        }
    );
    assert_eq!(
        raku.call("big", &[]).unwrap(),
        RakuValue::BigInt("1180591620717411303424".into())
    );
    let RakuValue::Hash(h) = raku
        .call("pair-up", &[RakuValue::Int(2), RakuValue::Int(3)])
        .unwrap()
    else {
        panic!("a Hash");
    };
    assert_eq!(h.get("a"), Some(&RakuValue::Int(2)));
    assert_eq!(h.get("b"), Some(&RakuValue::Int(5)));
    assert_eq!(
        raku.call(
            "id",
            &[RakuValue::List(vec![RakuValue::Int(1), RakuValue::Nil])]
        )
        .unwrap(),
        RakuValue::List(vec![RakuValue::Int(1), RakuValue::Nil])
    );
}

/// A value in an item container arrives as the value. A Hash holds a Bool in
/// one, so `%( a => True )` used to hand the host an `Other` whose text was
/// `Bool::True`.
#[test]
fn an_itemized_value_arrives_as_what_it_holds() {
    let mut raku = Raku::builder().build();
    let hash = |pairs: &[(&str, RakuValue)]| {
        RakuValue::Hash(
            pairs
                .iter()
                .map(|(key, value)| (key.to_string(), value.clone()))
                .collect(),
        )
    };
    let (yes, no) = (RakuValue::Bool(true), RakuValue::Bool(false));
    for (code, expected) in [
        ("%( a => True )", hash(&[("a", yes.clone())])),
        ("%( a => (1 == 2) )", hash(&[("a", no.clone())])),
        ("my %h; %h<a> = True; %h", hash(&[("a", yes.clone())])),
        ("{ a => !True }", hash(&[("a", no.clone())])),
        ("%( a => True )<a>", yes.clone()),
        (
            "%( a => %( b => True ) )",
            hash(&[("a", hash(&[("b", yes.clone())]))]),
        ),
        (
            "%( a => [True, False] )",
            hash(&[("a", RakuValue::List(vec![yes.clone(), no.clone()]))]),
        ),
        (
            "$[1, 2]",
            RakuValue::List(vec![RakuValue::Int(1), RakuValue::Int(2)]),
        ),
        (
            "[$[1, True], $%( a => 2 )]",
            RakuValue::List(vec![
                RakuValue::List(vec![RakuValue::Int(1), yes.clone()]),
                hash(&[("a", RakuValue::Int(2))]),
            ]),
        ),
        ("my $x = True; $x", yes.clone()),
        ("$(True)", yes.clone()),
    ] {
        assert_eq!(raku.eval(code).unwrap(), expected, "{code}");
    }
    raku.run("sub flags() { %( on => True, off => False, n => 1 ) }")
        .unwrap();
    assert_eq!(
        raku.call("flags", &[]).unwrap(),
        hash(&[("on", yes), ("off", no), ("n", RakuValue::Int(1))])
    );
}

#[test]
fn other_values_carry_their_type_and_raku() {
    let mut raku = Raku::builder().build();
    raku.run("sub ver() { v1.2 }").unwrap();
    assert_eq!(
        raku.call("ver", &[]).unwrap(),
        RakuValue::Other {
            type_name: "Version".into(),
            raku: "v1.2".into()
        }
    );
}

#[test]
fn errors_say_what_failed() {
    let mut raku = Raku::builder().build();
    let err = raku.run("say 'before'; die 'boom'").unwrap_err();
    assert_eq!(err.kind(), ErrorKind::Runtime);
    assert_eq!(err.message(), "boom");
    assert_eq!(err.output().stdout, "before\n");
    let err = raku.run("say (1").unwrap_err();
    assert_eq!(err.kind(), ErrorKind::Compile);
    // The interpreter is still usable.
    assert_eq!(raku.run("say 3").unwrap().stdout, "3\n");
}

#[test]
fn exit_ends_the_run_not_the_host() {
    let mut raku = Raku::builder().build();
    let out = raku.run("say 'a'; exit 3; say 'b'").unwrap();
    assert_eq!(out.stdout, "a\n");
    assert!(out.exited);
    assert_eq!(out.exit_code, 3);
    let out = raku.run("say 'again'").unwrap();
    assert_eq!(out.stdout, "again\n");
    assert!(!out.exited);
}

#[test]
fn args_and_program_name() {
    let mut raku = Raku::builder()
        .args(["x", "y"])
        .program_name("host.raku")
        .build();
    let out = raku
        .run("say @*ARGS.join(','); say $*PROGRAM-NAME")
        .unwrap();
    assert_eq!(out.stdout, "x,y\nhost.raku\n");
}

#[test]
fn a_raku_moved_to_another_thread_still_runs() {
    let mut raku = Raku::builder().build();
    raku.run("sub f { 7 }").unwrap();
    let handle = std::thread::spawn(move || {
        let out = raku.run("say f() + (^10).map(* * 2).sum").unwrap();
        out.stdout
    });
    assert_eq!(handle.join().unwrap(), "97\n");
}

#[test]
fn check_runs_nothing() {
    let diags = check("BEGIN { die 'ran' }; say (1");
    assert!(!diags.is_empty());
    assert!(diags.iter().all(|d| !d.message.contains("ran")));
}

#[test]
fn core_modules_are_built_in() {
    let mut raku = Raku::builder().build();
    let out = raku
        .run("use Test; plan 1; ok 1, 'built in'; say &ok.file")
        .unwrap();
    assert!(
        out.stdout
            .starts_with("1..1\nok 1 - built in\nmutsu:core/Rakudo-Core/lib/Test.rakumod"),
        "{}",
        out.stdout
    );
    let out = raku.run("use NativeCall; say 'loaded'").unwrap();
    assert_eq!(out.stdout, "loaded\n");
}

#[test]
fn bundled_distributions_only_with_bundle_dir() {
    let mut raku = Raku::builder().build();
    let err = raku.run("use Base64; say 1").unwrap_err();
    assert!(err.message().contains("Base64"), "{}", err.message());

    // The workspace root's `modules/` (this file compiles into mutsu-cli's
    // integration binary).
    let modules = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modules");
    let mut raku = Raku::builder().bundle_dir(&modules).build();
    let out = raku
        .run("use Base64; say encode-base64('hi', :str); use Test; say &ok.file")
        .unwrap();
    assert_eq!(
        out.stdout,
        "aGk=\nmutsu:core/Rakudo-Core/lib/Test.rakumod (Test)\n"
    );
}

#[test]
fn eval_returns_the_last_value_and_keeps_state() {
    let mut raku = Raku::builder().build();
    assert_eq!(raku.eval("my $x = 41").unwrap(), RakuValue::Int(41));
    assert_eq!(raku.eval("$x + 1").unwrap(), RakuValue::Int(42));
    assert_eq!(
        raku.eval("[1, 'a']").unwrap(),
        RakuValue::List(vec![RakuValue::Int(1), RakuValue::Str("a".into())])
    );
    // A declaration has no value, and does not repeat the previous one.
    assert_eq!(
        raku.eval("sub triple($n) { $n * 3 }").unwrap(),
        RakuValue::Nil
    );
    assert_eq!(
        raku.call("triple", &[RakuValue::Int(2)]).unwrap(),
        RakuValue::Int(6)
    );
    // A run sees what an eval declared.
    assert_eq!(raku.run("say $x").unwrap().stdout, "41\n");
    let err = raku.eval("die 'boom'").unwrap_err();
    assert_eq!(err.kind(), ErrorKind::Runtime);
    assert!(err.message().contains("boom"), "{}", err.message());
}

#[test]
fn output_callback_gets_stdout_and_stderr() {
    use std::sync::{Arc, Mutex};
    let seen: Arc<Mutex<Vec<(String, bool)>>> = Arc::default();
    let sink = Arc::clone(&seen);
    let mut raku = Raku::builder()
        .output(move |text, is_err| sink.lock().unwrap().push((text.to_string(), is_err)))
        .build();
    let out = raku.run("say 1; note 'warn'; print 'x'").unwrap();
    assert_eq!(out.stdout, "");
    assert_eq!(out.stderr, "");
    let seen = seen.lock().unwrap().clone();
    let stdout: String = seen
        .iter()
        .filter(|(_, e)| !e)
        .map(|(t, _)| t.as_str())
        .collect();
    let stderr: String = seen
        .iter()
        .filter(|(_, e)| *e)
        .map(|(t, _)| t.as_str())
        .collect();
    assert_eq!(stdout, "1\nx");
    assert_eq!(stderr, "warn\n");
}

#[test]
fn output_callback_gets_thread_output() {
    use std::sync::{Arc, Mutex};
    let seen: Arc<Mutex<String>> = Arc::default();
    let sink = Arc::clone(&seen);
    let mut raku = Raku::builder()
        .output(move |text, _| sink.lock().unwrap().push_str(text))
        .build();
    raku.run("await start { say 'from a thread' }; say 'main'")
        .unwrap();
    assert_eq!(*seen.lock().unwrap(), "from a thread\nmain\n");
}

#[test]
fn set_input_feeds_stdin() {
    let mut raku = Raku::builder().build();
    raku.set_input("one\ntwo\n");
    let out = raku.run("say get; say lines.join(',')").unwrap();
    assert_eq!(out.stdout, "one\ntwo\n");
    raku.set_input("abc");
    assert_eq!(
        raku.eval("$*IN.slurp").unwrap(),
        RakuValue::Str("abc".into())
    );
    assert_eq!(raku.eval("$*IN.eof").unwrap(), RakuValue::Bool(true));
}

#[test]
fn raku_and_program_name() {
    let mut raku = Raku::builder().build();
    assert_eq!(
        raku.raku(&RakuValue::Str("a\"b".into())).unwrap(),
        "\"a\\\"b\""
    );
    assert_eq!(
        raku.raku(&RakuValue::Rat {
            numerator: 1,
            denominator: 3
        })
        .unwrap(),
        "<1/3>"
    );
    raku.set_program_name("host.raku");
    assert_eq!(
        raku.eval("$*PROGRAM-NAME").unwrap(),
        RakuValue::Str("host.raku".into())
    );
}

#[test]
fn eval_after_an_exit_returns_its_own_value() {
    let mut raku = Raku::builder().build();
    assert!(raku.run("exit 3").unwrap().exited);
    assert_eq!(raku.eval("1 + 1").unwrap(), RakuValue::Int(2));
}

#[test]
fn call_prefers_the_programs_routine_over_a_builtin() {
    let mut raku = Raku::builder().build();
    raku.run("sub kv(%h) { %h<b> }; multi sub uc(Int $n) { $n + 1 }")
        .unwrap();
    let mut h = std::collections::BTreeMap::new();
    h.insert("a".to_string(), RakuValue::Int(1));
    h.insert("b".to_string(), RakuValue::Int(2));
    // The program's own `kv`, not the builtin (#22576).
    assert_eq!(
        raku.call("kv", &[RakuValue::Hash(h)]).unwrap(),
        RakuValue::Int(2)
    );
    assert_eq!(
        raku.call("uc", &[RakuValue::Int(4)]).unwrap(),
        RakuValue::Int(5)
    );
    // A name the program never declared still calls the builtin.
    assert_eq!(
        raku.call("lc", &[RakuValue::Str("AB".into())]).unwrap(),
        RakuValue::Str("ab".into())
    );
}
