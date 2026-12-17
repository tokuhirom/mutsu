//! The alias table that maps an encoding name as Raku code spells it
//! (`latin-1`, `UTF8`, `windows1252`, ...) to the one label the decoders use.

/// The canonical label for `name`, or `None` when it is not an encoding
/// mutsu can decode.
// Cost: O(n), n = label length.
pub fn normalize_builtin_encoding_label(name: &str) -> Option<String> {
    let lowered = name.to_lowercase();
    let normalized = match lowered.as_str() {
        "utf8-c8" => "utf8-c8",
        "utf8" | "utf-8" => "utf-8",
        "utf16" | "utf-16" => "utf-16",
        "utf16le" | "utf-16le" => "utf-16le",
        "utf16be" | "utf-16be" => "utf-16be",
        "ascii" => "ascii",
        "latin-1" | "latin1" | "iso-8859-1" => "iso-8859-1",
        "windows932" | "windows-932" => "windows-932",
        "windows1251" | "windows-1251" => "windows-1251",
        "windows1252" | "windows-1252" => "windows-1252",
        other => {
            if encoding_rs::Encoding::for_label(other.as_bytes()).is_some() {
                other
            } else {
                return None;
            }
        }
    };
    Some(normalized.to_string())
}
