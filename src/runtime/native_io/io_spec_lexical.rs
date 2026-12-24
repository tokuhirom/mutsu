//! The path rules of the four `IO::Spec` classes, on plain strings: no
//! filesystem, no interpreter state (a caller passes the current directory).
//! `IO::Spec::*`'s methods and the lexical methods of `IO::Path` both answer
//! from here, so a path has one meaning per class.
//!
//! The rules are Rakudo's, quirks included, because the methods are visible one
//! by one: `Win32` reads `/` and `\` alike, `Cygwin` is `Win32` written with
//! `/`, and `QNX` is `Unix` with a node name (`//node`) in front.

use super::io_spec_kind::SpecKind;

/// Whether `c` separates segments under Win32 rules.
// Cost: O(1).
fn is_slash(c: char) -> bool {
    c == '/' || c == '\\'
}

/// The length of a drive (`C:`) at the start of `path`, 0 without one.
// Cost: O(1).
fn drive_len(path: &str) -> usize {
    let b = path.as_bytes();
    if b.len() >= 2 && b[0].is_ascii_alphabetic() && b[1] == b':' {
        2
    } else {
        0
    }
}

/// The length of `\\server` at the start of `path`, 0 without a server name.
// Cost: O(n), n = chars of the server name.
fn server_len(path: &str) -> usize {
    let mut chars = path.chars();
    if !(chars.next().is_some_and(is_slash) && chars.next().is_some_and(is_slash)) {
        return 0;
    }
    match path[2..].find(is_slash).unwrap_or(path.len() - 2) {
        0 => 0,
        name => 2 + name,
    }
}

/// The length of `\\server\share` at the start of `path`: the share may be
/// missing at the end of the path (`\\server\`), but not before a separator.
// Cost: O(n), n = chars of the volume.
fn unc_len(path: &str) -> usize {
    let server = server_len(path);
    if server == 0 || server == path.len() {
        return 0;
    }
    let after = &path[server + 1..];
    let share = after.find(is_slash).unwrap_or(after.len());
    if share == 0 && !after.is_empty() {
        return 0;
    }
    server + 1 + share
}

/// The volume of a Win32 path (`C:`, `\\server\share`) and what follows it.
// Cost: O(n), n = chars of the volume.
fn split_volume(path: &str) -> (&str, &str) {
    let len = match drive_len(path) {
        0 => unc_len(path),
        drive => drive,
    };
    path.split_at(len)
}

/// Whether `path` is absolute under the class's rules.
// Cost: O(1).
pub(crate) fn is_absolute(kind: SpecKind, path: &str) -> bool {
    match kind {
        SpecKind::Unix | SpecKind::Qnx => path.starts_with('/'),
        SpecKind::Win32 | SpecKind::Cygwin => path[drive_len(path)..].starts_with(is_slash),
    }
}

/// Removes each `name/..` pair of `segments`, as `:parent` asks for.
// Cost: O(n), n = segments.
fn drop_parents(segments: Vec<&str>) -> Vec<&str> {
    let mut kept: Vec<&str> = Vec::with_capacity(segments.len());
    for segment in segments {
        if segment == ".." && kept.last().is_some_and(|last| *last != "..") {
            kept.pop();
        } else {
            kept.push(segment);
        }
    }
    kept
}

/// `path` in the class's canonical form: no repeated separators, no `.`
/// segments, no `..` above a root, and with `parent` no `name/..` either.
// Cost: O(n), n = chars of the path.
pub(crate) fn canonpath(kind: SpecKind, path: &str, parent: bool) -> String {
    match kind {
        SpecKind::Unix => canonpath_unix(path, parent),
        SpecKind::Qnx => canonpath_node(path, parent),
        SpecKind::Cygwin => {
            let mut path = canonpath_node(&path.replace('\\', "/"), parent);
            // Unlike QNX's, a node alone is written as a directory.
            if path.len() > 2 && path.starts_with("//") && !path[2..].contains('/') {
                path.push('/');
            }
            path
        }
        SpecKind::Win32 if path.is_empty() => String::new(),
        SpecKind::Win32 => canonpath_win32(path, &[], parent),
    }
}

// Cost: O(n), n = chars of the path.
fn canonpath_unix(path: &str, parent: bool) -> String {
    if path.is_empty() {
        return String::new();
    }
    let rooted = path.starts_with('/');
    let mut segments: Vec<&str> = path
        .split('/')
        .filter(|s| !s.is_empty() && *s != ".")
        .collect();
    if parent {
        segments = drop_parents(segments);
    }
    if rooted {
        let above = segments.iter().take_while(|s| **s == "..").count();
        segments.drain(..above);
    }
    match (rooted, segments.join("/")) {
        (true, joined) => format!("/{joined}"),
        (false, joined) if joined.is_empty() => ".".to_string(),
        (false, joined) => joined,
    }
}

/// `canonpath` of a path that may start with a node name (`//node/dir`), which
/// stays as it is.
// Cost: O(n), n = chars of the path.
fn canonpath_node(path: &str, parent: bool) -> String {
    let node = match path.strip_prefix("//") {
        Some(after) if !after.is_empty() && !after.starts_with('/') => {
            2 + after.find('/').unwrap_or(after.len())
        }
        _ => 0,
    };
    if node == 0 {
        return canonpath_unix(path, parent);
    }
    let (node, rest) = path.split_at(node);
    if rest.is_empty() || rest == "/" {
        return node.to_string();
    }
    format!("{node}{}", canonpath_unix(rest, parent))
}

/// The canonical Win32 path of `first` followed by the directories `rest`: the
/// volume or root is `first`'s, the segments are everybody's.
// Cost: O(n), n = chars of all the parts.
fn canonpath_win32(first: &str, rest: &[&str], parent: bool) -> String {
    let root = match drive_len(first) {
        0 => match unc_len(first).max(server_len(first)) {
            0 => usize::from(first.starts_with(is_slash)),
            unc => unc,
        },
        drive => drive + usize::from(first[drive..].starts_with(is_slash)),
    };
    let (volume, path) = first.split_at(root);
    let mut volume = volume.replace('/', "\\");
    if drive_len(&volume) > 0 {
        volume[..1].make_ascii_uppercase();
    } else if volume.starts_with("\\\\") && !volume.ends_with('\\') {
        volume.push('\\');
    }
    let mut segments: Vec<&str> = std::iter::once(path)
        .chain(rest.iter().copied())
        .flat_map(|part| part.split(is_slash))
        .filter(|s| !s.is_empty() && *s != ".")
        .collect();
    if parent {
        segments = drop_parents(segments);
    }
    if volume.ends_with('\\') {
        let above = segments.iter().take_while(|s| **s == "..").count();
        segments.drain(..above);
    }
    if segments.is_empty() {
        // `\\host\share\` is written `\\host\share`.
        if volume.len() > 2 && volume.starts_with("\\\\") {
            volume.pop();
        }
        return if volume.is_empty() {
            ".".to_string()
        } else {
            volume
        };
    }
    volume + &segments.join("\\")
}

/// The directory made of `parts`, in canonical form.
// Cost: O(n), n = chars of the parts.
pub(crate) fn catdir(kind: SpecKind, parts: &[&str]) -> String {
    let Some((first, rest)) = parts.split_first() else {
        return String::new();
    };
    match kind {
        SpecKind::Win32 if first.is_empty() => canonpath_win32("\\", parts, false),
        SpecKind::Win32 => canonpath_win32(first, rest, false),
        SpecKind::Unix => canonpath_unix(&(parts.join("/") + "/"), false),
        SpecKind::Qnx => canonpath_node(&(parts.join("/") + "/"), false),
        // The first separators that meet become one `/`, so nothing here reads
        // as a network path; other `\`s stay as they are.
        SpecKind::Cygwin => {
            let path = canonpath_unix(&(parts.join("/") + "/"), false);
            let doubled = path
                .as_bytes()
                .windows(2)
                .position(|pair| pair.iter().all(|b| is_slash(char::from(*b))));
            match doubled {
                Some(at) => format!("{}/{}", &path[..at], path[at..].trim_start_matches(is_slash)),
                None => path,
            }
        }
    }
}

/// The volume, directory and file name of `path`, which concatenate to it. With
/// `nofile` the path is all directory. A trailing `.` or `..` segment is one.
// Cost: O(n), n = chars of the path.
pub(crate) fn splitpath(kind: SpecKind, path: &str, nofile: bool) -> (String, String, String) {
    let slashed;
    let (volume, rest, slash): (&str, &str, fn(char) -> bool) = match kind {
        SpecKind::Unix | SpecKind::Qnx => ("", path, |c| c == '/'),
        SpecKind::Win32 => {
            let (volume, rest) = split_volume(path);
            (volume, rest, is_slash)
        }
        SpecKind::Cygwin => {
            slashed = path.replace('\\', "/");
            let (volume, rest) = split_volume(&slashed);
            (volume, rest, is_slash)
        }
    };
    let file = match rest.rfind(slash) {
        _ if nofile => rest.len(),
        None => 0,
        Some(last) if matches!(&rest[last + 1..], "." | "..") => rest.len(),
        Some(last) => last + 1,
    };
    let (dir, file) = rest.split_at(file);
    (volume.to_string(), dir.to_string(), file.to_string())
}

/// The path `splitpath`'s three parts make. A Unix path has no volume.
// Cost: O(n), n = chars of the parts.
pub(crate) fn catpath(kind: SpecKind, volume: &str, dir: &str, file: &str) -> String {
    match kind {
        SpecKind::Unix | SpecKind::Qnx => {
            if dir.is_empty() || file.is_empty() || dir.ends_with('/') || file.starts_with('/') {
                format!("{dir}{file}")
            } else {
                format!("{dir}/{file}")
            }
        }
        SpecKind::Win32 => {
            let mut out = volume.to_string();
            // A relative path on a drive (`C:foo`) takes no separator.
            if !volume.is_empty()
                && !dir.is_empty()
                && drive_len(volume) == 0
                && !volume.ends_with(is_slash)
                && !dir.starts_with(is_slash)
            {
                out.push('\\');
            }
            out.push_str(dir);
            if !dir.is_empty() && !file.is_empty() && !dir.ends_with(is_slash) {
                out.push('\\');
            }
            out.push_str(file);
            out
        }
        SpecKind::Cygwin => {
            catpath(SpecKind::Win32, volume, dir, file).replace('\\', "/")
        }
    }
}

/// The volume, dirname and basename of `path` (`IO::Path.parts`): trailing
/// separators do not count, and a root is its own basename.
// Cost: O(n), n = chars of the path.
pub(crate) fn split(kind: SpecKind, path: &str) -> (String, String, String) {
    let (volume, rest, slash): (&str, &str, fn(char) -> bool) = match kind {
        SpecKind::Unix | SpecKind::Qnx => ("", path, |c| c == '/'),
        SpecKind::Win32 | SpecKind::Cygwin => {
            let (volume, rest) = match split_volume(path) {
                // A server alone is no volume here.
                (volume, _) if drive_len(volume) == 0 && volume.ends_with(is_slash) => ("", path),
                split => split,
            };
            (volume, rest, is_slash)
        }
    };
    let sep = if kind == SpecKind::Win32 { "\\" } else { "/" };
    let trimmed = rest.trim_end_matches(slash);
    let (dirname, basename) = if trimmed.is_empty() {
        if drive_len(volume) == 0 && !volume.is_empty() {
            (sep, sep)
        } else if !rest.is_empty() {
            (&rest[..1], sep)
        } else if !volume.is_empty() {
            (".", "")
        } else {
            ("", "")
        }
    } else {
        match trimmed.rfind(slash) {
            None => (".", trimmed),
            Some(last) => match trimmed[..last].trim_end_matches(slash) {
                "" => (&trimmed[..1], &trimmed[last + 1..]),
                dir => (dir, &trimmed[last + 1..]),
            },
        }
    };
    let written = |s: &str| {
        if kind == SpecKind::Cygwin {
            s.replace('\\', "/")
        } else {
            s.to_string()
        }
    };
    (written(volume), written(dirname), written(basename))
}

/// The path `split`'s three parts make: a dirname of `.` is left out.
// Cost: O(n), n = chars of the parts.
pub(crate) fn join(kind: SpecKind, volume: &str, dirname: &str, basename: &str) -> String {
    let root = |part: &str| part == "/" || (part == "\\" && !matches!(kind, SpecKind::Unix | SpecKind::Qnx));
    if root(dirname) && root(basename) {
        // `split` writes a root twice, and a network volume's root is implied.
        let network = !volume.is_empty() && drive_len(volume) == 0;
        let implied = network && !matches!(kind, SpecKind::Unix | SpecKind::Qnx);
        return catpath(kind, volume, if implied { "" } else { dirname }, "");
    }
    let dirname = if dirname == "." && !basename.is_empty() {
        ""
    } else {
        dirname
    };
    catpath(kind, volume, dirname, basename)
}

/// `path` made absolute against `base`, itself made absolute against `cwd`.
// Cost: O(n), n = chars of the three.
pub(crate) fn rel2abs(kind: SpecKind, path: &str, base: &str, cwd: &str) -> String {
    match kind {
        SpecKind::Unix | SpecKind::Qnx => {
            if path.starts_with('/') {
                canonpath(kind, path, false)
            } else if base.starts_with('/') || base == cwd {
                canonpath(kind, &format!("{base}/{path}"), false)
            } else {
                canonpath(kind, &format!("{cwd}/{base}/{path}"), false)
            }
        }
        // No volume of the base's is added to a rooted path.
        SpecKind::Cygwin if is_absolute(kind, path) => {
            canonpath(SpecKind::Win32, path, false).replace('\\', "/")
        }
        SpecKind::Cygwin => rel2abs(SpecKind::Win32, path, base, cwd).replace('\\', "/"),
        SpecKind::Win32 => {
            if drive_len(path) > 0 && is_absolute(kind, path) {
                return canonpath(kind, path, false);
            }
            if path.starts_with(is_slash) {
                // Rooted, but the volume is the base's.
                let volume = match split_volume(base) {
                    ("", _) => split_volume(cwd).0,
                    (volume, _) => volume,
                };
                return canonpath(kind, &format!("{volume}{path}"), false);
            }
            let base = if is_absolute(kind, base) || base == cwd {
                canonpath(kind, base, false)
            } else {
                rel2abs(kind, base, cwd, cwd)
            };
            let (_, dir, file) = splitpath(kind, path, false);
            let (volume, base_dir) = split_volume(&base);
            let joined = catpath(kind, volume, &catdir(kind, &[base_dir, &dir]), &file);
            canonpath(kind, &joined, false)
        }
    }
}

/// `path` as seen from `base`: the canonical path itself when they are on
/// different volumes. With an absolute path or base both are made absolute
/// against `cwd`, else both are read from the same unnamed directory.
// Cost: O(n), n = chars of the three.
pub(crate) fn abs2rel(kind: SpecKind, path: &str, base: &str, cwd: &str) -> String {
    if kind == SpecKind::Cygwin {
        return abs2rel(SpecKind::Win32, path, base, cwd).replace('\\', "/");
    }
    let root = if kind == SpecKind::Win32 { "\\" } else { "/" };
    let (path, base) = if is_absolute(kind, path) || is_absolute(kind, base) {
        (rel2abs(kind, path, cwd, cwd), rel2abs(kind, base, cwd, cwd))
    } else {
        (catdir(kind, &[root, path]), catdir(kind, &[root, base]))
    };
    let (path_volume, path_dirs, _) = splitpath(kind, &path, true);
    let (base_volume, base_dirs, _) = splitpath(kind, &base, true);
    if path_volume != base_volume {
        return path;
    }
    let slash: fn(char) -> bool = if kind == SpecKind::Win32 {
        is_slash
    } else {
        |c| c == '/'
    };
    let (path, base): (Vec<&str>, Vec<&str>) = (
        path_dirs.split(slash).collect(),
        base_dirs.split(slash).collect(),
    );
    if base_dirs == root {
        return canonpath(kind, &catdir(kind, &path[1..]), false);
    }
    let shared = path.iter().zip(&base).take_while(|(a, b)| a == b).count();
    let mut out = vec![".."; base.len() - shared];
    out.extend(&path[shared..]);
    if out.is_empty() {
        ".".to_string()
    } else {
        canonpath(kind, &catdir(kind, &out), false)
    }
}

/// The directory `path` is in, or for a path that only names the current or a
/// parent directory, the one above it (`..`, `../..`).
// Cost: O(n), n = chars of the path.
pub(crate) fn parent(kind: SpecKind, path: &str) -> String {
    let (volume, dirname, basename) = split(kind, path);
    if is_absolute(kind, path) {
        return join(kind, &volume, &dirname, "");
    }
    if dirname == "." && basename == "." {
        return join(kind, &volume, "", "..");
    }
    let climbs = basename == ".." && dirname.split(is_slash).all(|s| s == ".." || s == ".");
    if climbs {
        return join(kind, &volume, &catdir(kind, &[&dirname, ".."]), "..");
    }
    join(kind, &volume, &dirname, "")
}
