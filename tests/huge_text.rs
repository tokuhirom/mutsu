//! ADR-24071: a program that runs for longer than 0.3 s has its code moved onto
//! 2 MiB pages while its threads run in it.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]

use std::os::unix::process::CommandExt;
use std::process::{Command, Output};

/// Threads that call builtins, run regexes and throw across the move.
const BUSY: &str = r#"
sub work($id) {
    my $sum = 0;
    my $end = now + 1.2;
    my $rounds = 0;
    while now < $end || $rounds < 3 {
        $rounds++;
        my $part = 0;
        for ^40 -> $i {
            $part += "a{$i}b".comb(/\d/).join.Int;
            $part += (try { die "x" if $i %% 7; 1 }) // 2;
            $part += (1..$i).map(* * 2).grep(* %% 3).sum;
            $part += sprintf("%03d", $i).chars;
            $part += {a => $i, b => $id}.values.sort.head;
        }
        $sum = $part if $rounds == 1;
        die "round $rounds answered $part, not $sum" if $part != $sum;
    }
    $sum
}
say await (^4).map: -> $id { start work($id) };
"#;

/// Works for a second, leaving cycles for the collector.
const WORK: &str = r#"
my $end = now + 1;
while now < $end { my @o = ^50; @o[0] = @o; }
"#;

/// Answers, after [`WORK`] (an idle program is left alone), how much of the code is on anonymous huge pages.
const PROBE: &str = r#"
my $code = False;
my $huge = 0;
for '/proc/self/smaps'.IO.lines {
    when /^ <[0..9 a..f]>+ '-' <[0..9 a..f]>+ ' ' (\S+)/ { $code = ~$0 eq 'r-xp' }
    when /^ 'AnonHugePages:' \s+ (\d+)/ { $huge += +$0 if $code }
}
say $huge;
"#;

fn mutsu(code: &str) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_mutsu"));
    command.args(["-e", code]);
    command
}

fn stdout(output: Output) -> String {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "{:?}, stderr: {stderr}",
        output.status
    );
    String::from_utf8_lossy(&output.stdout).into_owned()
}

#[test]
fn threads_run_across_the_move() {
    let off = mutsu(BUSY).env("MUTSU_HUGE_TEXT", "off").output();
    let on = mutsu(BUSY).output();
    assert_eq!(stdout(on.unwrap()), stdout(off.unwrap()));
}

#[test]
fn the_switch_keeps_the_file_pages() {
    let output = mutsu(&format!("{WORK}{PROBE}"))
        .env("MUTSU_HUGE_TEXT", "off")
        .output();
    assert_eq!(stdout(output.unwrap()).trim(), "0");
}

#[test]
fn the_code_is_on_huge_pages() {
    let huge = stdout(mutsu(&format!("{WORK}{PROBE}")).output().unwrap());
    // Whether the machine gives huge pages is its own choice (their setting,
    // the memory left, fragmentation), so none is not a failure.
    if huge.trim() == "0" {
        eprintln!("skipped: this machine gave no huge pages");
        return;
    }
    let kib: u64 = huge.trim().parse().unwrap();
    assert!(kib.is_multiple_of(2048) && kib <= 32 * 1024, "{kib} KiB");
}

#[test]
fn a_ban_on_new_code_pages_is_respected() {
    const PR_SET_MDWE: libc::c_int = 65;
    let refuse_exec_gain = || {
        let (gain, unused): (libc::c_ulong, libc::c_ulong) = (1, 0);
        // SAFETY: takes no pointer. An older kernel refuses it, and the program
        // then runs as in the other tests.
        unsafe { libc::prctl(PR_SET_MDWE, gain, unused, unused, unused) };
        Ok(())
    };
    // The JIT needs new code pages as well: this is about the move alone.
    let mut command = mutsu(&format!("{WORK}say (^1000).map(* + 1).sum"));
    command.env("MUTSU_JIT", "off");
    // SAFETY: the hook makes one system call between fork and exec.
    let output = unsafe { command.pre_exec(refuse_exec_gain) }.output();
    assert_eq!(stdout(output.unwrap()).trim(), "500500");
}
