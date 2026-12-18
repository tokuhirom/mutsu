//! The C ABI (ADR-20336 D2): the header and the library agree, a C program
//! that calls every function works, and the Rust side holds the contracts
//! that C cannot easily check (panic poisoning, threads).

use std::ffi::{CStr, CString};
use std::path::{Path, PathBuf};
use std::process::Command;

use mutsu_capi::*;

/// `target/<profile>`, where cargo put `libmutsu_capi`: the nearest
/// ancestor of this test binary that holds it, directly or under the
/// profile's directory (the test binary may sit in `deps/` or in a separate
/// build directory).
fn lib_dir() -> PathBuf {
    let profile = if cfg!(debug_assertions) {
        "debug"
    } else {
        "release"
    };
    let exe = std::env::current_exe().unwrap();
    for dir in exe.ancestors().skip(1) {
        for candidate in [dir.to_path_buf(), dir.join(profile)] {
            if candidate.join("libmutsu_capi.so").exists() {
                return candidate;
            }
        }
    }
    panic!("libmutsu_capi.so not found above {}", exe.display());
}

fn crate_dir() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
}

/// The function names `mutsu.h` declares.
fn header_functions() -> Vec<String> {
    let header = std::fs::read_to_string(crate_dir().join("include/mutsu.h")).unwrap();
    let mut names: Vec<String> = header
        .lines()
        .filter(|line| !line.trim_start().starts_with('*') && !line.contains("#define"))
        .flat_map(|line| {
            line.match_indices("mutsu_").filter_map(move |(i, _)| {
                let rest = &line[i..];
                let end = rest.find(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))?;
                rest[end..]
                    .starts_with('(')
                    .then(|| rest[..end].to_string())
            })
        })
        .collect();
    names.sort();
    names.dedup();
    names
}

#[test]
fn header_and_exports_agree() {
    if !cfg!(target_os = "linux") {
        eprintln!("skipped: the symbol check reads an ELF library");
        return;
    }
    let lib = lib_dir().join("libmutsu_capi.so");
    let Ok(out) = Command::new("nm")
        .args(["-D", "--defined-only"])
        .arg(&lib)
        .output()
    else {
        eprintln!("skipped: no nm");
        return;
    };
    let mut exported: Vec<String> = String::from_utf8_lossy(&out.stdout)
        .lines()
        .filter_map(|line| line.split_whitespace().last())
        .filter(|name| name.starts_with("mutsu_"))
        .map(str::to_string)
        .collect();
    exported.sort();
    exported.dedup();
    let declared = header_functions();
    assert!(declared.len() > 30, "parsed too few names: {declared:?}");
    assert_eq!(exported, declared);
}

#[test]
fn a_c_program_calls_every_function() {
    if !cfg!(target_os = "linux") {
        eprintln!("skipped: linked the Linux way");
        return;
    }
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let exe = std::env::temp_dir().join(format!("mutsu-capi-smoke-{}", std::process::id()));
    let compiled = Command::new(&cc)
        .arg("-std=c99")
        .arg("-Wall")
        .arg("-Werror")
        .arg("-I")
        .arg(crate_dir().join("include"))
        .arg(crate_dir().join("tests/c/smoke.c"))
        .arg("-o")
        .arg(&exe)
        .arg("-L")
        .arg(lib_dir())
        .arg("-lmutsu_capi")
        .arg(format!("-Wl,-rpath,{}", lib_dir().display()))
        .status();
    match compiled {
        Err(_) => {
            eprintln!("skipped: no C compiler ({cc})");
            return;
        }
        Ok(status) => assert!(status.success(), "the C program did not compile"),
    }
    let run = Command::new(&exe).output().unwrap();
    let _ = std::fs::remove_file(&exe);
    assert!(
        run.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run.stdout),
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&run.stdout), "ok\n");
}

fn c(s: &str) -> CString {
    CString::new(s).unwrap()
}

unsafe fn eval_int(m: *mut MutsuInterp, src: &str) -> i64 {
    let mut v = std::ptr::null_mut();
    let src = c(src);
    assert_eq!(unsafe { mutsu_eval(m, src.as_ptr(), &mut v) }, MUTSU_OK);
    let n = unsafe { mutsu_value_int(v) };
    unsafe { mutsu_value_free(v) };
    n
}

#[test]
fn interpreters_run_on_several_threads_at_once() {
    let handles: Vec<_> = (0..4)
        .map(|i| {
            std::thread::spawn(move || unsafe {
                let m = mutsu_new(std::ptr::null());
                assert!(!m.is_null());
                let n = eval_int(m, &format!("my $n = {i}; [+] (1..100).map(* + $n)"));
                mutsu_free(m);
                n
            })
        })
        .collect();
    for (i, handle) in handles.into_iter().enumerate() {
        assert_eq!(handle.join().unwrap(), 5050 + 100 * i as i64);
    }
}

#[test]
fn an_interpreter_on_its_own_thread_keeps_its_state() {
    unsafe {
        let config = MutsuConfig {
            size: std::mem::size_of::<MutsuConfig>() as u32,
            stack_size: 64 << 20,
            lib_paths: std::ptr::null(),
            bundle_dir: std::ptr::null(),
            precompile_modules: 0,
            args: std::ptr::null(),
            program_name: std::ptr::null(),
        };
        let m = mutsu_new(&config);
        assert!(!m.is_null());
        assert_eq!(eval_int(m, "my $x = 20; $x"), 20);
        // Used from another thread, as mutsu.h allows.
        let m_addr = m as usize;
        let n = std::thread::spawn(move || eval_int(m_addr as *mut MutsuInterp, "$x * 2"))
            .join()
            .unwrap();
        assert_eq!(n, 40);
        mutsu_free(m);
    }
}

#[test]
fn a_short_config_reads_only_what_it_covers() {
    unsafe {
        // A host built against a header whose MutsuConfig ended at
        // `stack_size`: the fields after it must not be read.
        #[repr(C)]
        struct OldConfig {
            size: u32,
            stack_size: usize,
        }
        let old = OldConfig {
            size: std::mem::size_of::<OldConfig>() as u32,
            stack_size: 0,
        };
        let m = mutsu_new((&old as *const OldConfig).cast());
        assert!(!m.is_null());
        assert_eq!(eval_int(m, "1 + 1"), 2);
        mutsu_free(m);
    }
}

#[test]
fn errors_and_null_arguments() {
    unsafe {
        let m = mutsu_new(std::ptr::null());
        let mut v = std::ptr::null_mut();
        let src = c("die X::AdHoc.new(payload => 'bad')");
        assert_eq!(mutsu_eval(m, src.as_ptr(), &mut v), MUTSU_ERROR);
        assert!(v.is_null());
        let msg = CStr::from_ptr(mutsu_last_error(m)).to_str().unwrap();
        assert!(msg.contains("bad"), "{msg}");
        assert_eq!(
            CStr::from_ptr(mutsu_last_error_type(m)).to_str().unwrap(),
            "X::AdHoc"
        );
        assert_eq!(
            mutsu_eval(std::ptr::null_mut(), src.as_ptr(), &mut v),
            MUTSU_FATAL
        );
        let bad_utf8 = [0xffu8, 0];
        assert_eq!(mutsu_eval(m, bad_utf8.as_ptr().cast(), &mut v), MUTSU_FATAL);
        // A fatal argument error does not poison the interpreter.
        assert_eq!(eval_int(m, "7"), 7);
        mutsu_free(m);
    }
}
