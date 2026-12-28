// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The source of a class in its `.beam` file (BT-5166).
//!
//! A workspace changes a method by compiling the whole class again, so it needs the
//! source that the loaded code was built from. For a dependency the `.bt` file can be
//! newer than that, or gone, so the build puts the text it compiled into a chunk of
//! the `.beam`. The VM does not keep that chunk when it loads the module.
//!
//! The build worker writes the chunk (`beamtalk_source_chunk.erl`). It gets the text in
//! a file beside the `.core` file, which it deletes.

use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};

/// The name of the chunk, as in `beamtalk_source_chunk.erl`. The tests below run both.
pub(crate) const SOURCE_CHUNK: &str = "BtSr";

/// Extension of the file with the text for the build worker.
pub(crate) const SOURCE_EXTENSION: &str = "source";

fn source_file(core_file: &Utf8Path) -> Utf8PathBuf {
    core_file.with_extension(SOURCE_EXTENSION)
}

/// Leave `source`, which `core_file` was generated from, for the build worker.
pub(super) fn write_source(core_file: &Utf8Path, source: &str) -> Result<()> {
    let file = source_file(core_file);
    std::fs::write(&file, source)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write '{file}'"))
}

/// `beam` without its source chunk; `None` if it has none (or is no BEAM file).
pub(crate) fn without_source(beam: &[u8]) -> Option<Vec<u8>> {
    const HEADER: usize = 12;
    if beam.get(..4)? != b"FOR1" || beam.get(8..HEADER)? != b"BEAM" {
        return None;
    }
    let mut at = HEADER;
    while at < beam.len() {
        let name = beam.get(at..at + 4)?;
        let size = u32::from_be_bytes(beam.get(at + 4..at + 8)?.try_into().ok()?);
        // Chunks are padded to four bytes.
        let end = at + 8 + usize::try_from(size).ok()?.next_multiple_of(4);
        if name == SOURCE_CHUNK.as_bytes() {
            let mut without = beam[..at].to_vec();
            without.extend_from_slice(beam.get(end..)?);
            let form_size = u32::try_from(without.len() - 8).ok()?;
            without[4..8].copy_from_slice(&form_size.to_be_bytes());
            return Some(without);
        }
        at = end;
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::beam_compiler::{BeamCompiler, compile_source};
    use beamtalk_cli::env::Env;
    use std::fs;

    /// What `beamtalk_source_chunk` reads from `beam`, or `error`, and the code's MD5.
    fn read_with_erlang(beam: &Utf8Path) -> String {
        let (runtime, layout) = beamtalk_cli::repl_startup::find_runtime_dir_with_layout().unwrap();
        let ebin =
            beamtalk_cli::repl_startup::beam_paths_for_layout(&runtime, layout).compiler_ebin;
        let output = beamtalk_process::erl::ErlCommand::probe(&Env::from_process())
            .arg("-noshell")
            .arg("-pa")
            .arg(&ebin)
            .arg("-eval")
            .arg(
                "ok = io:setopts([{encoding, unicode}]), \
                 {ok, Beam} = file:read_file(os:getenv(\"BEAM_FILE\")), \
                 {ok, {_, Md5}} = beam_lib:md5(Beam), \
                 Source = case beamtalk_source_chunk:read(Beam) of \
                     {ok, S} -> S; error -> <<\"error\">> end, \
                 io:format(\"~ts|~ts\", [binary:encode_hex(Md5), Source]), halt(0).",
            )
            .env("BEAM_FILE", beam)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        String::from_utf8(output.stdout).unwrap()
    }

    /// The build worker writes the chunk that the workspace reads and a release leaves
    /// out: the text that was compiled, and never a part of the code.
    #[test]
    fn a_beam_has_the_source_it_was_built_from() {
        let temp = tempfile::TempDir::new().unwrap();
        let dir = Utf8Path::from_path(temp.path()).unwrap();
        let (file, core) = (dir.join("chunked.bt"), dir.join("chunked.core"));
        let source =
            "// ½ of it → a comment\nObject subclass: Chunked\n\n  class v -> Integer => 1\n";
        fs::write(&file, source).unwrap();
        let options = beamtalk_core::CompilerOptions::default();
        compile_source(&file, "chunked", &core, &options).unwrap();
        // The file is newer than the build now.
        fs::write(&file, "Object subclass: Chunked\n").unwrap();
        let beams = BeamCompiler::new(dir.join("ebin"))
            .compile_batch(std::slice::from_ref(&core))
            .unwrap();
        assert!(!source_file(&core).exists());

        let [beam] = beams.as_slice() else {
            panic!("{beams:?}")
        };
        let built = read_with_erlang(beam);
        assert_eq!(built.split_once('|').unwrap().1, source);

        let without = without_source(&fs::read(beam).unwrap()).expect("a source chunk");
        assert_eq!(without_source(&without), None);
        fs::write(beam, without).unwrap();
        let md5 = built.split_once('|').unwrap().0;
        assert_eq!(read_with_erlang(beam), format!("{md5}|error"));
    }

    /// Nobody edits the standard library in a workspace.
    #[test]
    fn a_stdlib_class_leaves_no_source() {
        let temp = tempfile::TempDir::new().unwrap();
        let dir = Utf8Path::from_path(temp.path()).unwrap();
        let (file, core) = (dir.join("plain.bt"), dir.join("plain.core"));
        fs::write(&file, "Object subclass: Plain\n").unwrap();
        let options = beamtalk_core::CompilerOptions {
            stdlib_mode: true,
            ..Default::default()
        };
        compile_source(&file, "plain", &core, &options).unwrap();
        assert!(core.exists() && !source_file(&core).exists());
    }

    #[test]
    fn a_broken_beam_is_left_alone() {
        for bytes in [
            &b""[..],
            b"FOR1",
            b"FOR1\0\0\0\x08BEAMBtSr",
            b"not a beam at all",
        ] {
            assert_eq!(without_source(bytes), None);
        }
    }
}
