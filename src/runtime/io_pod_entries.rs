use super::*;

impl Interpreter {
    pub(crate) fn collect_paragraph(lines: &[&str], mut idx: usize) -> (String, usize) {
        let mut text = String::new();
        while idx < lines.len() {
            let trimmed = lines[idx].trim_start();
            if trimmed.is_empty() || trimmed.starts_with('=') {
                break;
            }
            text.push_str(lines[idx]);
            text.push('\n');
            idx += 1;
        }
        (text, idx)
    }

    pub(crate) fn normalize_pod_text(parts: &[String]) -> String {
        // Join all parts, then collapse runs of breaking whitespace into single spaces.
        // Non-breaking whitespace (U+00A0, U+202F, U+2060, U+FEFF) is preserved as-is.
        let joined = parts.join(" ");
        let mut result = String::new();
        let mut in_breaking_ws = false;
        for ch in joined.chars() {
            if Self::is_breaking_whitespace(ch) {
                if !in_breaking_ws && !result.is_empty() {
                    result.push(' ');
                }
                in_breaking_ws = true;
            } else {
                in_breaking_ws = false;
                result.push(ch);
            }
        }
        // Trim trailing space
        if result.ends_with(' ') {
            result.pop();
        }
        result
    }

    /// Returns true for whitespace characters that should be normalized (collapsed)
    /// in Pod text. Non-breaking spaces (U+00A0, U+202F, U+2060, U+FEFF) are NOT
    /// considered breaking and are preserved as-is.
    fn is_breaking_whitespace(ch: char) -> bool {
        matches!(
            ch,
            ' ' | '\t' | '\n' | '\r' | '\x0B' | '\x0C' | '\u{1680}' | '\u{180E}' | '\u{2000}'
                ..='\u{200A}' | '\u{2028}' | '\u{2029}' | '\u{205F}' | '\u{3000}'
        )
    }

    /// Collect a paragraph and parse formatting codes in the text.
    fn collect_pod_para_formatted(
        lines: &[&str],
        mut idx: usize,
        end_target: Option<&str>,
    ) -> (Value, usize) {
        // Only a paragraph's FIRST line is measured against the margin (by the
        // caller); rakudo runs its continuation lines on to the next blank line
        // or directive whatever their indentation (`A` then `    B` is one
        // `Para` "A B", not a `Para` and a `Code`).
        let mut para_lines = Vec::new();
        while idx < lines.len() {
            let trimmed = lines[idx].trim_start();
            if trimmed.is_empty() || Self::active_pod_directive(lines[idx], end_target).is_some() {
                break;
            }
            para_lines.push(lines[idx].trim().to_string());
            idx += 1;
        }
        let text = Self::normalize_pod_text(&para_lines);
        if text.is_empty() {
            (Self::make_pod_para(Vec::new()), idx)
        } else {
            if Self::may_hold_formatting_code(&text) {
                (Self::make_pod_para_with_formatting(&text), idx)
            } else {
                (Self::make_pod_para(vec![text]), idx)
            }
        }
    }

    /// Collect consecutive indented lines as a Pod::Block::Code.
    /// Groups lines with the same base indentation level.
    /// When indentation changes, this returns and lets the caller create a new block.
    fn collect_pod_code_block(
        lines: &[&str],
        mut idx: usize,
        end_target: Option<&str>,
    ) -> (Value, usize) {
        // Determine base indentation from first line
        let base_indent = lines[idx].len() - lines[idx].trim_start().len();
        let mut code_lines: Vec<&str> = Vec::new();

        while idx < lines.len() {
            let trimmed = lines[idx].trim_start();
            if Self::active_pod_directive(lines[idx], end_target).is_some() {
                break;
            }
            if trimmed.is_empty() {
                // Blank line: include it if the next non-blank line is at the
                // base indentation or deeper (rakudo keeps collecting code then).
                // Peek ahead.
                let mut peek = idx + 1;
                while peek < lines.len() && lines[peek].trim().is_empty() {
                    peek += 1;
                }
                if peek < lines.len() {
                    let next_trimmed = lines[peek].trim_start();
                    if !next_trimmed.is_empty() {
                        let next_indent = lines[peek].len() - next_trimmed.len();
                        if next_indent >= base_indent {
                            // Include the blank line(s) and continue
                            code_lines.push("");
                            idx += 1;
                            continue;
                        }
                    }
                }
                // End of this code block
                break;
            }
            let indent = lines[idx].len() - trimmed.len();
            if indent == 0 {
                // Not indented → not a code block line
                break;
            }
            if indent < base_indent {
                // Different base indentation → different code block
                break;
            }
            // Strip the base indentation
            if lines[idx].len() >= base_indent {
                code_lines.push(&lines[idx][base_indent..]);
            } else {
                code_lines.push(trimmed);
            }
            idx += 1;
        }

        // Remove trailing empty lines
        while code_lines.last().is_some_and(|l| l.is_empty()) {
            code_lines.pop();
        }

        let text = code_lines.join("\n");
        (Self::make_pod_code(text), idx)
    }

    pub(crate) fn collect_pod_para_with_inline(
        lines: &[&str],
        mut idx: usize,
        inline: &str,
        end_target: Option<&str>,
    ) -> (Option<Value>, usize) {
        let mut para_lines = Vec::new();
        if !inline.trim().is_empty() {
            para_lines.push(inline.trim().to_string());
        }
        while idx < lines.len() {
            let trimmed = lines[idx].trim_start();
            if trimmed.is_empty() || Self::active_pod_directive(lines[idx], end_target).is_some() {
                break;
            }
            para_lines.push(lines[idx].trim().to_string());
            idx += 1;
        }
        if para_lines.is_empty() {
            return (None, idx);
        }
        let text = Self::normalize_pod_text(&para_lines);
        if text.is_empty() {
            (Some(Self::make_pod_para(Vec::new())), idx)
        } else {
            if Self::may_hold_formatting_code(&text) {
                (Some(Self::make_pod_para_with_formatting(&text)), idx)
            } else {
                (Some(Self::make_pod_para(vec![text])), idx)
            }
        }
    }

    fn pod_block_allows_flush_directives(end_target: Option<&str>) -> bool {
        match end_target {
            None => true,
            Some("pod") => true,
            Some(target) => Self::parse_item_level(target).is_some(),
        }
    }

    pub(crate) fn active_pod_directive<'a>(
        line: &'a str,
        end_target: Option<&str>,
    ) -> Option<(&'a str, &'a str)> {
        let trimmed = line.trim_start();
        let (directive, rest) = Self::parse_pod_directive_line(trimmed)?;
        let has_indent = trimmed.len() != line.len();

        if directive == "end" {
            let target = rest.split_whitespace().next().unwrap_or_default();
            if end_target.is_some_and(|expected| expected == target) {
                return Some((directive, rest));
            }
        }

        if Self::pod_block_allows_flush_directives(end_target) || has_indent {
            Some((directive, rest))
        } else {
            None
        }
    }

    fn parse_pod_directive_line(line: &str) -> Option<(&str, &str)> {
        let trimmed = line.trim_start();
        // Nearly every source line is not a directive: reject it before
        // building a whitespace splitter.
        if !trimmed.starts_with('=') {
            return None;
        }
        let token = trimmed.split_whitespace().next()?;
        let directive = token.strip_prefix('=')?;
        let first = directive.as_bytes().first().copied()?;
        if !first.is_ascii_alphabetic() {
            return None;
        }
        if !directive
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_')
        {
            return None;
        }
        let rest = trimmed[token.len()..].trim_start();
        Some((directive, rest))
    }

    pub(crate) fn parse_heading_level(directive: &str) -> Option<&str> {
        let level = directive.strip_prefix("head")?;
        if level.is_empty() || !level.chars().all(|c| c.is_ascii_digit()) {
            return None;
        }
        Some(level)
    }

    /// The column a Pod line's text starts at.
    // Cost: O(n), n = line length.
    pub(crate) fn pod_line_indent(line: &str) -> usize {
        line.len() - line.trim_start().len()
    }

    /// The *current whitespace* after a directive's block: rakudo's
    /// `interpret-implicit-code-blocks` (RakuAST) sets it to the sub-block's
    /// `leading-whitespace`, the indentation of its first paragraph once the
    /// block's own margin is stripped, added here to `block_margin` (the
    /// enclosing block's margin) to stay in absolute columns. An abbreviated
    /// block whose text follows on the same line (`=head1 X`), a block whose
    /// body is itself read for implicit code (`=item`, `=pod`, ...)
    /// and a block with no body start a fresh margin (`=defn` does not: its
    /// first line is the verbatim term); `=for head1` followed
    /// by a line indented 4 deeper sets it 4 deeper. `=end` and `=config`
    /// leave it as it is (`None`).
    // Cost: O(k + n), k = lines scanned to the block's first body line,
    // n = length of `rest`.
    fn pod_directive_current_ws(
        lines: &[&str],
        idx: usize,
        directive: &str,
        rest: &str,
        block_margin: usize,
    ) -> Option<usize> {
        if matches!(directive, "end" | "config" | "") {
            return None;
        }
        let delimited = matches!(directive, "begin" | "for");
        let block = if delimited {
            rest.split_whitespace().next().unwrap_or_default()
        } else {
            directive
        };
        if !delimited && !rest.trim().is_empty() {
            return Some(block_margin);
        }
        if Self::parse_item_level(block).is_some()
            || matches!(
                block,
                "pod" | "rakudoc" | "nested" | "section" | "cell"
            )
        {
            return Some(block_margin);
        }
        let directive_indent = Self::pod_line_indent(lines[idx]);
        let mut first = idx + 1;
        if directive == "begin" {
            while first < lines.len() && lines[first].trim().is_empty() {
                first += 1;
            }
        }
        let Some(line) = lines.get(first).filter(|l| !l.trim().is_empty()) else {
            return Some(block_margin);
        };
        let relative = Self::pod_line_indent(line).saturating_sub(directive_indent);
        Some(block_margin + relative)
    }

    /// `vmargin` is the indentation of the delimited block's `=begin` line, the
    /// block's margin; the loop reuses it as the *current whitespace* an
    /// implicit code block is told apart by (see `pod_directive_current_ws`).
    pub(crate) fn collect_pod_entries(
        lines: &[&str],
        mut idx: usize,
        end_target: Option<&str>,
        mut vmargin: usize,
    ) -> (Vec<Value>, usize) {
        let block_margin = vmargin;
        let mut entries = Vec::new();
        while idx < lines.len() {
            let trimmed = lines[idx].trim_start();
            if trimmed.is_empty() {
                idx += 1;
                continue;
            }
            if let Some((directive, rest)) = Self::active_pod_directive(lines[idx], end_target) {
                if let Some(ws) =
                    Self::pod_directive_current_ws(lines, idx, directive, rest, block_margin)
                {
                    vmargin = ws;
                }
                if directive == "end" {
                    let target = rest.split_whitespace().next().unwrap_or_default();
                    if end_target.is_some_and(|expected| expected == target) {
                        return (entries, idx + 1);
                    }
                    idx += 1;
                    continue;
                }
                if directive == "comment" {
                    let (comment, next_idx) = Self::collect_pod_comment_paragraph(lines, idx, rest);
                    entries.push(comment);
                    idx = next_idx;
                    continue;
                }
                if directive == "config" {
                    let type_name = rest.split_whitespace().next().unwrap_or_default();
                    let after_type = rest
                        .strip_prefix(type_name)
                        .map(str::trim_start)
                        .unwrap_or_default();
                    let (cfg, _) = Self::parse_pod_config(after_type);
                    entries.push(Self::make_pod_config(type_name, cfg));
                    idx += 1;
                    continue;
                }
                if directive == "table" {
                    let (numbered, rest_after) = Self::extract_numbered_alias(rest);
                    let (mut config, _) = Self::parse_pod_config(rest_after);
                    if numbered {
                        config.insert("numbered".to_string(), Value::int(1));
                    }
                    let (headers, rows, next_idx) =
                        Self::collect_table_rows_with_headers(lines, idx + 1);
                    if !rows.is_empty() || !headers.is_empty() || numbered || !config.is_empty() {
                        entries.push(Self::make_pod_table_full(headers, rows, config));
                    }
                    idx = next_idx.max(idx + 1);
                    continue;
                }
                if directive == "for" {
                    let target = rest.split_whitespace().next().unwrap_or_default();
                    if target.is_empty() {
                        idx += 1;
                        continue;
                    }
                    let inline = rest
                        .strip_prefix(target)
                        .map(str::trim_start)
                        .unwrap_or_default();
                    if target == "comment" {
                        let (comment, next_idx) =
                            Self::collect_pod_comment_paragraph(lines, idx, inline);
                        entries.push(comment);
                        idx = next_idx;
                        continue;
                    }
                    if target == "defn" {
                        let (config, leftover) = Self::parse_pod_config(inline);
                        let (defn, next_idx) = Self::build_pod_defn_paragraph(
                            lines,
                            idx + 1,
                            leftover,
                            config,
                            end_target,
                        );
                        entries.push(defn);
                        idx = next_idx.max(idx + 1);
                        continue;
                    }
                    if target == "table" {
                        let (numbered, inline_after) = Self::extract_numbered_alias(inline);
                        let (mut config, _) = Self::parse_pod_config(inline_after);
                        if numbered {
                            config.insert("numbered".to_string(), Value::int(1));
                        }
                        let (headers, rows, next_idx) =
                            Self::collect_table_rows_with_headers(lines, idx + 1);
                        entries.push(Self::make_pod_table_full(headers, rows, config));
                        idx = next_idx.max(idx + 1);
                        continue;
                    }
                    if target == "code" {
                        // `=for code` is a verbatim code paragraph, not a named
                        // block: its lines must not be re-wrapped into a Para.
                        let (numbered, inline_after) = Self::extract_numbered_alias(inline);
                        let (mut config, leftover) = Self::parse_pod_config(inline_after);
                        if numbered {
                            config.insert("numbered".to_string(), Value::int(1));
                        }
                        let (code_lines, next_idx) =
                            Self::collect_pod_code_paragraph(lines, idx + 1, leftover, end_target);
                        entries.push(Self::make_pod_code_block(code_lines, config));
                        idx = next_idx.max(idx + 1);
                        continue;
                    }
                    let (numbered, inline_after) = Self::extract_numbered_alias(inline);
                    let (mut config, leftover) = Self::parse_pod_config(inline_after);
                    if numbered {
                        config.insert("numbered".to_string(), Value::int(1));
                    }
                    let mut cont_idx = idx + 1;
                    while cont_idx < lines.len() {
                        let cont = lines[cont_idx].trim_start();
                        if cont.starts_with("= ") || cont.starts_with("=\t") {
                            let cont_str = cont[1..].trim_start();
                            let (more, _) = Self::parse_pod_config(cont_str);
                            config.extend(more);
                            cont_idx += 1;
                        } else {
                            break;
                        }
                    }
                    let (para, next_idx) =
                        Self::collect_pod_para_with_inline(lines, cont_idx, leftover, end_target);
                    let mut contents = Vec::new();
                    if let Some(para) = para {
                        contents.push(para);
                    }
                    entries.push(Self::make_pod_block_for_target(target, contents, config));
                    idx = next_idx.max(idx + 1);
                    continue;
                }
                if directive == "begin" {
                    let target = rest.split_whitespace().next().unwrap_or_default();
                    if target.is_empty() {
                        idx += 1;
                        continue;
                    }
                    if target == "comment" {
                        idx += 1;
                        let mut raw = String::new();
                        while idx < lines.len() {
                            if let Some((end_directive, end_rest)) =
                                Self::active_pod_directive(lines[idx], Some("comment"))
                                && end_directive == "end"
                                && end_rest.split_whitespace().next().unwrap_or_default()
                                    == "comment"
                            {
                                idx += 1;
                                break;
                            }
                            raw.push_str(lines[idx]);
                            raw.push('\n');
                            idx += 1;
                        }
                        entries.push(Self::make_pod_comment(raw));
                        continue;
                    }
                    if target == "defn" {
                        let after_target = rest.strip_prefix(target).unwrap_or("");
                        let (config, _) = Self::parse_pod_config(after_target);
                        let (defn, next_idx) =
                            Self::build_pod_defn_delimited(lines, idx + 1, config);
                        entries.push(defn);
                        idx = next_idx.max(idx + 1);
                        continue;
                    }
                    if target == "code" {
                        // =begin code ... =end code → Pod::Block::Code
                        // Collect raw text (no inner directive parsing)
                        let after_target = rest.strip_prefix(target).unwrap_or("");
                        let (code_config, _) = Self::parse_pod_config(after_target);
                        idx += 1;
                        let mut code_lines: Vec<&str> = Vec::new();
                        while idx < lines.len() {
                            if let Some((ed, er)) =
                                Self::active_pod_directive(lines[idx], Some("code"))
                                && ed == "end"
                                && er.split_whitespace().next().unwrap_or_default() == "code"
                            {
                                idx += 1;
                                break;
                            }
                            code_lines.push(lines[idx]);
                            idx += 1;
                        }
                        entries.push(Self::make_pod_code_block(
                            Self::dedent_pod_code_lines(&code_lines),
                            code_config,
                        ));
                        continue;
                    }
                    if target == "table" {
                        let after_target = rest.strip_prefix(target).unwrap_or("");
                        let (mut tbl_config, _) = Self::parse_pod_config(after_target);
                        idx += 1;
                        // Handle config continuation lines (= :key(value))
                        while idx < lines.len() {
                            let cont = lines[idx].trim_start();
                            if (cont.starts_with("= ") || cont.starts_with("=\t"))
                                && !Self::is_pod_table_separator(cont)
                            {
                                let cont_str = cont[1..].trim_start();
                                let (more, _) = Self::parse_pod_config(cont_str);
                                tbl_config.extend(more);
                                idx += 1;
                            } else {
                                break;
                            }
                        }
                        let mut table_lines: Vec<&str> = Vec::new();
                        while idx < lines.len() {
                            if let Some((ed, er)) =
                                Self::active_pod_directive(lines[idx], Some("table"))
                                && ed == "end"
                                && er.split_whitespace().next().unwrap_or_default() == "table"
                            {
                                idx += 1;
                                break;
                            }
                            table_lines.push(lines[idx]);
                            idx += 1;
                        }
                        let (headers, rows) = Self::parse_pod_table_lines(&table_lines);
                        entries.push(Self::make_pod_table_full(headers, rows, tbl_config));
                        continue;
                    }
                    let (contents, next_idx) = Self::collect_pod_entries(
                        lines,
                        idx + 1,
                        Some(target),
                        Self::pod_line_indent(lines[idx]),
                    );
                    let after_target = rest.strip_prefix(target).unwrap_or("");
                    let (config, _) = Self::parse_pod_config(after_target);
                    entries.push(Self::make_pod_block_for_target(target, contents, config));
                    idx = next_idx.max(idx + 1);
                    continue;
                }
                if let Some((level, inline)) = Self::parse_item_directive(trimmed) {
                    // `=item # text`: the `#` alias is `:numbered(1)` and is not
                    // part of the item's text.
                    let (numbered, inline) = Self::extract_numbered_alias(inline);
                    let (para, next_idx) =
                        Self::collect_pod_para_with_inline(lines, idx + 1, inline, end_target);
                    let mut item_contents = Vec::new();
                    if let Some(para) = para {
                        item_contents.push(para);
                    }
                    let mut item_config = ValueMap::default();
                    if numbered {
                        item_config.insert("numbered".to_string(), Value::int(1));
                    }
                    entries.push(Self::make_pod_item_with_config(
                        level,
                        item_contents,
                        item_config,
                    ));
                    idx = next_idx.max(idx + 1);
                    continue;
                }
                if directive == "defn" {
                    let (config, leftover) = Self::parse_pod_config(rest);
                    let (defn, next_idx) = Self::build_pod_defn_paragraph(
                        lines,
                        idx + 1,
                        leftover,
                        config,
                        end_target,
                    );
                    entries.push(defn);
                    idx = next_idx.max(idx + 1);
                    continue;
                }
                if directive == "code" {
                    // Abbreviated `=code`: a verbatim code paragraph.
                    let (numbered, rest_after) = Self::extract_numbered_alias(rest);
                    let (mut config, leftover) = Self::parse_pod_config(rest_after);
                    if numbered {
                        config.insert("numbered".to_string(), Value::int(1));
                    }
                    let (code_lines, next_idx) =
                        Self::collect_pod_code_paragraph(lines, idx + 1, leftover, end_target);
                    entries.push(Self::make_pod_code_block(code_lines, config));
                    idx = next_idx.max(idx + 1);
                    continue;
                }

                let (numbered, rest_after) = Self::extract_numbered_alias(rest);
                let mut config = ValueMap::default();
                if numbered {
                    config.insert("numbered".to_string(), Value::int(1));
                }
                let (para, next_idx) =
                    Self::collect_pod_para_with_inline(lines, idx + 1, rest_after, end_target);
                let mut contents = Vec::new();
                if let Some(para) = para {
                    contents.push(para);
                }
                if let Some(level) = Self::parse_heading_level(directive) {
                    entries.push(Self::make_pod_heading_with_config(level, contents, config));
                } else {
                    entries.push(Self::make_pod_named_with_config(
                        directive, contents, config,
                    ));
                }
                idx = next_idx.max(idx + 1);
                continue;
            }

            // Check if this line is indented → code block (only in pod/item blocks)
            let indent = lines[idx].len() - lines[idx].trim_start().len();
            let allows_code_blocks = matches!(end_target, Some("pod"))
                || end_target.is_some_and(|t| Self::parse_item_level(t).is_some());
            // rakudo's `interpret-implicit-code-blocks`: a paragraph at the
            // current whitespace is text; any other indented one is code and
            // becomes the current whitespace; one at the block's margin (or
            // less) is text and resets it.
            let is_code = allows_code_blocks && indent != vmargin && indent > block_margin;
            if allows_code_blocks && indent != vmargin {
                vmargin = indent.max(block_margin);
            }
            if is_code {
                let (code, next_idx) = Self::collect_pod_code_block(lines, idx, end_target);
                entries.push(code);
                idx = next_idx.max(idx + 1);
            } else {
                let (para, next_idx) = Self::collect_pod_para_formatted(lines, idx, end_target);
                entries.push(para);
                idx = next_idx.max(idx + 1);
            }
        }
        (entries, idx)
    }

    pub(crate) fn parse_item_level(token: &str) -> Option<i64> {
        let suffix = token
            .strip_prefix("=item")
            .or_else(|| token.strip_prefix("item"))?;
        if suffix.is_empty() {
            return Some(1);
        }
        suffix.parse::<i64>().ok().filter(|n| *n > 0)
    }

    pub(crate) fn parse_item_directive(line: &str) -> Option<(i64, &str)> {
        let trimmed = line.trim_start();
        let rest = trimmed.strip_prefix("=item")?;
        let digit_len = rest.bytes().take_while(|b| b.is_ascii_digit()).count();
        let level = if digit_len == 0 {
            1
        } else {
            rest[..digit_len].parse::<i64>().ok().filter(|n| *n > 0)?
        };
        let after = &rest[digit_len..];
        if let Some(ch) = after.chars().next()
            && !ch.is_whitespace()
        {
            return None;
        }
        Some((level, after.trim_start()))
    }
}
