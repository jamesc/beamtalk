// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared TOML helpers for `beamtalk.toml` parsing.
//!
//! **DDD Context:** Compilation
//!
//! A leaf module below every manifest consumer (`diagnostics_policy` here,
//! `beamtalk-project`'s dependency parser, `beamtalk-package`'s manifest
//! parser), so the "what type is this value" wording used in error messages
//! has exactly one definition.

/// Return a human-readable TOML type name for error messages.
#[must_use]
pub fn value_type_name(value: &toml::Value) -> &'static str {
    match value {
        toml::Value::String(_) => "string",
        toml::Value::Integer(_) => "integer",
        toml::Value::Float(_) => "float",
        toml::Value::Boolean(_) => "boolean",
        toml::Value::Datetime(_) => "datetime",
        toml::Value::Array(_) => "array",
        toml::Value::Table(_) => "table",
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_every_toml_value_variant() {
        let doc: toml::Table = toml::from_str(
            r#"
            s = "x"
            i = 1
            f = 1.5
            b = true
            d = 1979-05-27T07:32:00Z
            a = [1]
            t = { k = 1 }
            "#,
        )
        .expect("valid toml");
        let name = |k: &str| value_type_name(&doc[k]);
        assert_eq!(name("s"), "string");
        assert_eq!(name("i"), "integer");
        assert_eq!(name("f"), "float");
        assert_eq!(name("b"), "boolean");
        assert_eq!(name("d"), "datetime");
        assert_eq!(name("a"), "array");
        assert_eq!(name("t"), "table");
    }
}
