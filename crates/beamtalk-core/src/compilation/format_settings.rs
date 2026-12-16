// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `[format]` section of `beamtalk.toml` (BT-6344).
//!
//! ```toml
//! [format]
//! line-length = 100
//! ```
//!
//! `line-length` is the one width `beamtalk fmt` lays out to and the
//! `long-line` lint checks against. The parser lives here, once, so the
//! manifest reader, the CLI, the language server and the compiler port cannot
//! disagree on what a valid section is.

use crate::unparse::LineLength;

/// Why a `[format]` section is not valid.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum FormatSettingsError {
    /// The manifest is not valid TOML.
    #[error("invalid TOML: {0}")]
    InvalidToml(String),
    /// `[format]` is not a table.
    #[error("[format] must be a table, found {0}")]
    NotATable(&'static str),
    /// A key other than `line-length`.
    #[error("[format] has an unknown key '{0}' — expected 'line-length'")]
    UnknownKey(String),
    /// `line-length` is not a whole number.
    #[error("[format] line-length must be a whole number, found {0}")]
    NotAnInteger(&'static str),
    /// `line-length` is a number outside the accepted range.
    #[error("[format] {0}")]
    OutOfRange(#[from] crate::unparse::LineLengthError),
}

/// The line length a `[format]` value sets; the default when it is absent.
///
/// # Errors
///
/// [`FormatSettingsError`] for a section that is not a table, an unknown key,
/// or a `line-length` that is not a whole number in range.
pub fn parse_line_length(format: Option<&toml::Value>) -> Result<LineLength, FormatSettingsError> {
    let Some(value) = format else {
        return Ok(LineLength::default());
    };
    let table = value
        .as_table()
        .ok_or_else(|| FormatSettingsError::NotATable(super::value_type_name(value)))?;
    if let Some(key) = table.keys().find(|k| k.as_str() != "line-length") {
        return Err(FormatSettingsError::UnknownKey(key.clone()));
    }
    match table.get("line-length") {
        None => Ok(LineLength::default()),
        Some(toml::Value::Integer(n)) => Ok(LineLength::new(*n)?),
        Some(other) => Err(FormatSettingsError::NotAnInteger(super::value_type_name(
            other,
        ))),
    }
}

/// [`parse_line_length`] over the text of a whole `beamtalk.toml`.
///
/// # Errors
///
/// [`FormatSettingsError`], as for [`parse_line_length`], or for invalid TOML.
pub fn parse_line_length_from_manifest_toml(
    manifest_toml: &str,
) -> Result<LineLength, FormatSettingsError> {
    let value: toml::Value = toml::from_str(manifest_toml)
        .map_err(|e: toml::de::Error| FormatSettingsError::InvalidToml(e.to_string()))?;
    parse_line_length(value.get("format"))
}

/// The `[format] line-length` of `<root>/beamtalk.toml`; `Ok(default)` when
/// there is no manifest.
///
/// # Errors
///
/// A message naming the manifest and the problem when it cannot be read or
/// its `[format]` section is invalid. `beamtalk fmt` reports it and stops
/// rather than format to a width the project did not ask for.
pub fn read_line_length_for_root(root: &std::path::Path) -> Result<LineLength, String> {
    let manifest_path = root.join("beamtalk.toml");
    match std::fs::read_to_string(&manifest_path) {
        Ok(content) => parse_line_length_from_manifest_toml(&content)
            .map_err(|e| format!("{}: {e}", manifest_path.display())),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(LineLength::default()),
        Err(e) => Err(format!("could not read {}: {e}", manifest_path.display())),
    }
}

/// [`read_line_length_for_root`] for a surface that must keep working with a
/// bad manifest (the language server, the compiler port): the default, with
/// the problem logged at `WARN`. `beamtalk build` and `fmt` report it loudly.
#[must_use]
pub fn load_line_length_for_root(root: &std::path::Path) -> LineLength {
    read_line_length_for_root(root).unwrap_or_else(|e| {
        tracing::warn!(error = %e, "invalid [format] settings; using the default line length");
        LineLength::default()
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(toml: &str) -> Result<usize, FormatSettingsError> {
        parse_line_length_from_manifest_toml(toml).map(LineLength::get)
    }

    #[test]
    fn absent_section_and_absent_key_are_the_default() {
        assert_eq!(parse("[package]\nname = \"a\"\n"), Ok(100));
        assert_eq!(parse("[format]\n"), Ok(100));
    }

    #[test]
    fn a_value_in_range_is_taken() {
        assert_eq!(parse("[format]\nline-length = 80\n"), Ok(80));
        assert_eq!(parse("[format]\nline-length = 120\n"), Ok(120));
    }

    #[test]
    fn bad_sections_are_named() {
        let e = parse("[format]\nline-length = 5\n")
            .unwrap_err()
            .to_string();
        assert!(e.contains("from 20 to 1000"), "{e}");
        let e = parse("[format]\nline-length = \"80\"\n")
            .unwrap_err()
            .to_string();
        assert!(e.contains("whole number"), "{e}");
        let e = parse("[format]\nwidth = 80\n").unwrap_err().to_string();
        assert!(e.contains("unknown key 'width'"), "{e}");
        let e = parse("format = 3\n").unwrap_err().to_string();
        assert!(e.contains("must be a table"), "{e}");
    }

    #[test]
    fn a_root_without_a_manifest_is_the_default() {
        let dir = tempfile::tempdir().unwrap();
        assert_eq!(load_line_length_for_root(dir.path()).get(), 100);
        assert!(read_line_length_for_root(dir.path()).is_ok());
    }

    #[test]
    fn a_root_reads_its_manifest_and_a_bad_one_is_an_error_or_the_default() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("beamtalk.toml"),
            "[format]\nline-length = 90\n",
        )
        .unwrap();
        assert_eq!(load_line_length_for_root(dir.path()).get(), 90);
        std::fs::write(
            dir.path().join("beamtalk.toml"),
            "[format]\nline-length = 1\n",
        )
        .unwrap();
        assert!(read_line_length_for_root(dir.path()).is_err());
        assert_eq!(load_line_length_for_root(dir.path()).get(), 100);
    }
}
