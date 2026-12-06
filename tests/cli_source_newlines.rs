use std::io::Write;
use std::process::{Command, Stdio};

// Reduced from the CRLF script containing Template::Nest's render test.
const SOURCE: &str = "say 'a\r\nb'.ords.join(',');";

#[test]
fn streamed_source_normalizes_crlf() {
    for args in [&[][..], &["-"][..]] {
        let mut child = Command::new(env!("CARGO_BIN_EXE_mutsu"))
            .args(args)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        child
            .stdin
            .take()
            .unwrap()
            .write_all(SOURCE.as_bytes())
            .unwrap();
        let output = child.wait_with_output().unwrap();
        assert!(output.status.success());
        assert_eq!(output.stdout, b"97,10,98\n");
    }
}

#[test]
fn file_source_normalizes_crlf_but_inline_source_preserves_it() {
    let path =
        std::env::temp_dir().join(format!("mutsu-source-newlines-{}.raku", std::process::id()));
    let mut file = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&path)
        .unwrap();
    file.write_all(SOURCE.as_bytes()).unwrap();
    drop(file);
    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .arg(&path)
        .output();
    std::fs::remove_file(path).unwrap();
    let output = output.unwrap();
    assert!(output.status.success());
    assert_eq!(output.stdout, b"97,10,98\n");

    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", SOURCE])
        .output()
        .unwrap();
    assert!(output.status.success());
    assert_eq!(output.stdout, b"97,13,10,98\n");
}
